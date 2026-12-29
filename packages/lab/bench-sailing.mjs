// Replay a placement in the same CLI and Wasm sessions as the interactive hosts.
import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {parseArgs} from 'node:util';
import {gunzipSync} from 'node:zlib';
import {addSessions} from './session-pack.mjs';
import {checkPose, withSession} from './session-probe.mjs';

const {values:args} = parseArgs({options:{
  sessions:{type:'string'}, player:{type:'string'}, compiler:{type:'string'},
  spawn:{type:'string',default:'launch'}, entity:{type:'string',default:'Hobie16'},
  target:{type:'string',default:'20'}, steps:{type:'string',default:'1280'},
  opponents:{type:'string',default:'0'}
}});
const dt = .02;
const target = Number(args.target), steps = Number(args.steps), opponents = Number(args.opponents);
assert(Number.isFinite(target) && target >= 0);
assert(Number.isSafeInteger(steps) && steps >= 400);
assert([0,1,2].includes(opponents));
const commands = new Map([
  [0,['fleetSize',opponents]], [20,['winch',1]], [90,['winch',0]],
  [120,['winch',-1]], [210,['winch',0]], [260,['helm',-.3]], [320,['helm',0]]
]);

// Keep the original winch and steering replay intact before changing trim.
// Jib commands are meaningful only on the twin-sail rig.
const rig = args.entity === 'Hobie16';
if (rig && steps >= 700) {
  commands.set(359,['jibManual',1]);
  commands.set(360,['jib',.02]);
  commands.set(545,['jib',.97]);
}

async function placement() {
  const files = new Map();
  await addSessions((key,record) => files.set(key,record),args.sessions,args.player);
  const {placements} = JSON.parse(files.get('sessions/index.json').text());
  const entry = placements.find(e => e.entity === args.entity && e.spawn === args.spawn &&
      e.world === 'RumPakStd.Worlds.Ocean.World');
  assert(entry?.hasControls,'Missing interactive Ocean placement');
  const {default:init, Player} = await import(pathToFileURL(resolve(args.player,'rumoca_lab.js')));
  await init({module_or_path:await readFile(resolve(args.player,'rumoca_lab_bg.wasm'))});
  const image = resolve(args.sessions,entry.sha256 + '.rumsim');
  const start = performance.now();
  const player = entry.browser
    ? Player.prepared(gunzipSync(await readFile(files.get('sessions/'+entry.browser.sha256+'.programs').file)),
        Buffer.from(entry.sha256,'hex'),entry.entity,true,entry.links.length)
    : new Player(await readFile(image),entry.entity,true,entry.links.length);
  return {player,image,entry,loadMs:performance.now()-start};
}

function report(loadMs, elapsedMs, frames) {
  const sorted = frames.slice().sort((a,b)=>a-b);
  const round = x => Number(x.toFixed(3));
  return {
    loadMs:round(loadMs), elapsedMs:round(elapsedMs), simulatedSeconds:dt*frames.length,
    realtime:round(1000*dt*frames.length/elapsedMs),
    medianMs:round(sorted[Math.floor(.5*sorted.length)]),
    p95Ms:round(sorted[Math.floor(.95*sorted.length)]), worstMs:round(sorted.at(-1))
  };
}

function validate(inputs, observations) {
  assert.equal(inputs.get(20).get('winch'),1);
  assert.equal(inputs.get(120).get('winch'),-1);
  assert.equal(inputs.get(260).get('helm'),-.3);
  assert.equal(inputs.get(0).get('fleetSize'),opponents);
  const [initial,eased,hauled] = observations.map(o => o.payout);
  assert(eased > initial+.1 && hauled < initial,'The main must ease and haul under load');
  if (!rig) return;
  const [,out,back] = observations;
  assert(back.mainLoad > out.mainLoad,'Hauling must increase tackle load');
  assert(Math.abs(back.mainDrive) > 0 && Math.abs(back.mainTrim-out.mainTrim) > .05,
    'Changing tension should move the boom');
  if (steps >= 700) {
    const [loose,tight] = observations.slice(-2);
    assert.equal(inputs.get(359).get('jibManual'),1);
    assert.equal(inputs.get(359).get('deckManual'),0);
    assert.equal(inputs.get(360).get('jib'),.02);
    assert.equal(inputs.get(545).get('jib'),.97);
    assert(Math.abs(loose.jibDrive-tight.jibDrive) > .1,'Sheet torque should respond to trim');
    assert(Math.abs(loose.jibTrim-tight.jibTrim) > .05,'Jib did not move under load');
  }
}

function measureWeb(player, loadMs) {
  checkPose(player.frame(0).slice(0,7));
  const names = player.outputs();
  const instruments = player.instrument_names();
  const fields = ['speed','payout','heel','rudder'];
  if (rig) fields.push('mainLoad','mainDrive','mainTrim','portJib','starboardJib','jibDrive','jibTrim');
  for (const key of fields) assert(instruments.includes(key),'Missing observation '+key);
  const checkpoints = new Set([0,89,209,319,steps-1]);
  if (rig && steps >= 700) checkpoints.add(544);
  const frames = [], inputs = new Map(), observations = [], snapshots = [];
  const start = performance.now();
  for (let i=0; i<steps; i++) {
    const before = performance.now();
    if (commands.has(i)) {
      player.set_level(...commands.get(i));
    }
    const pose = player.frame(dt);
    if (commands.has(i)) inputs.set(i,new Map(player.inputs()));
    const values = player.instruments();
    assert([...pose,...values].every(Number.isFinite),'Invalid pose or instrument');
    if (checkpoints.has(i)) {
      observations.push(Object.fromEntries(fields.map(k => [k,values[instruments.indexOf(k)]])));
      snapshots.push([i,player.values()]);
    }
    frames.push(performance.now()-before);
  }
  const stats = report(loadMs,performance.now()-start,frames);
  assert(Math.abs(player.time()-dt*steps)<1e-6,'Web simulation clock stopped early');
  validate(inputs,observations);
  return {stats,names,inputs,snapshots,observations};
}

async function measureNative(image,{names,inputs,snapshots}) {
  const scratch = await mkdtemp(join(tmpdir(),'rumoca-sail-'));
  const init = performance.now();
  try {
    return await withSession(args.compiler,['sim','serve',image],scratch,async request => {
      const {engine} = await request('hello');
      const loadMs = performance.now()-init;
      const frames = [], samples = new Map(snapshots);
      const start = performance.now();
      let maxPositionErrorM = 0;
      for (let i=0; i<steps; i++) {
        const before = performance.now();
        if (inputs.has(i)) await request('ok',{command:'set_inputs',inputs:[...inputs.get(i)]});
        await request('ok',{command:'step',dt});
        const {time,values} = await request('values',{command:'values',names});
        assert(Math.abs(time-dt*(i+1))<1e-6,'Native simulation clock stopped early');
        checkPose(values.slice(0,7));
        if (samples.has(i)) {
          const delta = values.slice(0,3).map((x,j) => x-samples.get(i)[j]);
          maxPositionErrorM = Math.max(maxPositionErrorM,Math.hypot(...delta));
        }
        frames.push(performance.now()-before);
      }
      const stats = report(loadMs,performance.now()-start,frames);
      await request('closed',{command:'close'});
      return {...stats,engine:engine.engine,maxPositionErrorM};
    });
  } finally {
    await rm(scratch,{recursive:true,force:true});
  }
}
const {player,image,entry,loadMs} = await placement();
const web = measureWeb(player,loadMs);
player.free();
const native = args.compiler ? await measureNative(image,web) : undefined;
console.log(JSON.stringify({sha256:entry.sha256,entity:entry.entity,spawn:entry.spawn,opponents,
  dt,steps,target,web:web.stats,native,observations:web.observations},null,2));
if (native) assert(native.maxPositionErrorM < .1,'Host trajectories differ by over ten centimetres');
if ([web.stats,native].some(row => row && row.realtime < target)) process.exitCode = 1;
