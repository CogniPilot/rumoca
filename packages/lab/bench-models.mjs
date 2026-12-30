// Replay one real input stream and the requested renderer outputs through both
// interactive session APIs. Startup and every committed frame are measured separately.
import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {parseArgs} from 'node:util';
import {gunzipSync} from 'node:zlib';
import {addSessions, matchesSession} from './session-pack.mjs';
import {checkPose, withSession} from './session-probe.mjs';

const {values: args} = parseArgs({options:{
  sessions:{type:'string'}, player:{type:'string'}, compiler:{type:'string'},
  filter:{type:'string', default:'.*'}, dt:{type:'string', default:'.2'},
  frames:{type:'string', default:'60'}, target:{type:'string', default:'20'},
}});
const dt = Number(args.dt), frames = Number(args.frames), target = Number(args.target);
assert.ok(dt>0 && dt<=1 && Number.isSafeInteger(frames) && frames>=4 && target>0 && Number.isFinite(target));
assert(args.sessions && args.player && args.compiler,'Provide --sessions, --player and --compiler');
const files = new Map();
await addSessions((key,file) => files.set(key,file),args.sessions,args.player);
const index = JSON.parse(files.get('sessions/index.json').text());
const matches = new RegExp(args.filter);
const placements = index.placements.filter(e => matchesSession(matches,e));
assert.ok(placements.length,'No matching placements');
const {default:init, Player} = await import(pathToFileURL(resolve(args.player,'rumoca_lab.js')));
await init({module_or_path:await readFile(resolve(args.player,'rumoca_lab_bg.wasm'))});

const round = n => Number(n.toFixed(4));
function stats(loadMs, samples) {
  const elapsedMs = samples.reduce((sum,n) => sum+n,0);
  const sorted = samples.toSorted((a,b) => a-b);
  const count = samples.length;
  assert(count>=4,'Fewer than four active frames');
  return {loadMs:round(loadMs), elapsedMs:round(elapsedMs), realtime:round(1000*dt*count/elapsedMs),
    medianMs:round(sorted[Math.floor(.5*count)]), p95Ms:round(sorted[Math.floor(.95*count)]),
    worstMs:round(sorted.at(-1))};
}

async function open(e) {
  const id = e.hasControls ? e.entity : '';
  const digest = Buffer.from(e.sha256,'hex');
  if (e.browser) {
    const file = files.get('sessions/'+e.browser.sha256+'.programs').file;
    return Player.prepared(gunzipSync(await readFile(file)),digest,id,e.preset,e.links.length);
  }
  return new Player(await readFile(resolve(args.sessions,e.sha256+'.rumsim')),id,e.preset,e.links.length);
}

function stimulus(player) {
  const controls = player.dashboard().adjustments;
  if (player.inputs().some(([id]) => id==='arm') && player.keys().includes('ArrowUp')) {
    player.set_switch('arm',true);
    return {key:'ArrowUp', armed:true};
  }
  const axis = controls.find(c => ['axis','lever'].includes(c.gesture) && !c.requires && c.min<c.max);
  if (!axis) {
    const codes = player.keys();
    const key = ['ArrowLeft','KeyW','ArrowUp'].find(code => codes.includes(code));
    return key ? {key} : null;
  }
  const level = new Map(player.inputs()).get(axis.id);
  const start = axis.unit==='deg' ? level*180/Math.PI : level;
  const amount = (axis.max-axis.min)*.06;
  const pulse = start+amount>axis.max ? start-amount : start+amount;
  return {input:axis.id,start,pulse};
}

function sampleBrowser(player, start) {
  checkPose(player.frame(0).slice(0,7));
  const names = player.outputs(), command = stimulus(player), loadMs = performance.now()-start;
  const samples = [], poses = [], inputs = [];
  let initialPanel, changed = false;
  for (let i=0; i<frames; i++) {
    const begin = performance.now();
    const engage = i===Math.floor(frames/4);
    if (command && (engage || i===Math.floor(frames/2))) {
      if (command.key) player.key(command.key,engage);
      else player.set_level(command.input,engage ? command.pulse : command.start);
    }
    const pose = player.frame(dt).slice(0,7);
    const instruments = player.instruments(), paths = player.path_points();
    samples.push(performance.now()-begin);
    checkPose(pose);
    assert(Math.abs(player.time()-dt*(i+1))<1e-6,'Browser clock stopped at frame '+i);
    assert([...instruments, ...paths].every(Number.isFinite));
    poses.push(pose);
    inputs.push(player.submitted_inputs());
    if (command) {
      const panel = JSON.stringify(player.inputs());
      initialPanel ??= panel;
      changed ||= initialPanel !== panel;
    }
    // End at the committed impact. The held image has no solver time.
    if(player.awaiting_respawn())break;
  }
  if (command) assert(changed && inputs.some(frame => JSON.stringify(frame)!==JSON.stringify(inputs[0])),
    "Control input did not reach the solver");
  return {stats:stats(loadMs,samples),command,names,poses,inputs,terminal:player.awaiting_respawn()};
}

async function sampleNative(entry, web) {
  const folder = await mkdtemp(join(tmpdir(),'rumoca-model-rate-'));
  const file = resolve(args.sessions,entry.sha256+'.rumsim');
  const start = performance.now();
  try {
    return await withSession(args.compiler,['sim','serve',file],folder,async request => {
      const {engine} = await request('hello');
      const read = () => request('values',{command:'values',names:web.names});
      checkPose((await read()).values.slice(0,7));
      const loadMs = performance.now()-start, samples = [];
      let maxPositionErrorM=0, maxOrientationError=0;
      for (let i=0; i<web.poses.length; i++) {
        const begin = performance.now(), inputs = web.inputs[i];
        if (inputs.length) await request('ok',{command:'set_inputs',inputs});
        await request('ok',{command:'step',dt});
        const {time,values} = await read();
        samples.push(performance.now()-begin);
        assert(Math.abs(time-dt*(i+1))<1e-6,'Native clock stopped at frame '+i);
        const pose = values.slice(0,7), expected = web.poses[i];
        checkPose(pose);
        const error = (lo,hi,sign=1) => Math.hypot(...pose.slice(lo,hi).map((x,j) => x-sign*expected[j+lo]));
        maxPositionErrorM = Math.max(maxPositionErrorM,error(0,3));
        maxOrientationError = Math.max(maxOrientationError,Math.min(error(3,7),error(3,7,-1)));
      }
      await request('closed',{command:'close'});
      return {...stats(loadMs,samples),engine:engine.engine,maxPositionErrorM,maxOrientationError};
    });
  } finally {
    await rm(folder,{recursive:true,force:true});
  }
}

for (const entry of placements) {
  const {entity,world,spawn,sha256} = entry;
  const result = {entity,world,spawn,fidelity:entry.fidelity?.id ?? 'full',sha256,frames,dt,target,prepared:!!entry.browser};
  try {
    const start = performance.now();
    const player = await open(entry);
    let web;
    try { web = sampleBrowser(player,start); } finally { player.free(); }
    Object.assign(result,{browser:web.stats,command:web.command,outputs:web.names.length,
      activeFrames:web.poses.length,endedAtImpact:web.terminal});
    const native = result.native = await sampleNative(entry,web);
    assert(native.maxPositionErrorM < .1 && native.maxOrientationError < .01,'Host trajectories differ');
    result.passed = web.stats.realtime >= target && native.realtime >= target;
  } catch (e) {
    result.error = String(e.message ?? e);
  }
  if (!result.passed) process.exitCode=1;
  console.log(JSON.stringify(result));
}
