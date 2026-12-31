// Exercise the artifacts published by addSessions on the CLI and browser execution backends.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {gunzipSync} from 'node:zlib';
import {checkSessions} from './session-matrix.mjs';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {parseArgs} from 'node:util';
import {addSessions, matchesSession, sessionKey} from './session-pack.mjs';
import {probe, checkPose} from './session-probe.mjs';

function sample(player,dt) {
  const transforms = player.frame(dt);
  assert(transforms.length >= 7 && transforms.length % 7 === 0,'Incomplete transforms');
  for (let n=0; n<transforms.length; n+=7) checkPose(transforms.slice(n,n+7));
  return player.values();
}

function compare(names, values, reference) {
  assert.equal(values.length,names.length);
  for (const [n,name] of names.entries()) {
    assert(Math.abs(values[n]-reference[n]) < 1e-5,
      'Native and web differ at ' + name + ': ' + reference[n] + ' vs ' + values[n]);
  }
}

// Exercise the actual Wasm replay and scene guard on one published product.
// An empty measurement set still identifies the selected block and coverage.
function checkPlanning(Player,archive,digest,args,image,plain) {
  const wrong=Buffer.from(digest);
  wrong[0]^=1;
  const progress=[];
  assert.throws(()=>Player.prepared_for_plan(archive,wrong,...args,s=>progress.push(s)),/another scene/);
  assert.deepEqual(progress,[]);
  const profile='{"processor":[],"device":[]}';
  assert.throws(()=>plain.prepared_hardware_plan(profile,1),/No pending hardware plan/);
  const inspected=Player.prepared_for_plan(archive,digest,...args);
  try {
    const portable=plain.hardware_plan(image,profile,1);
    assert.deepEqual(JSON.parse(inspected.prepared_hardware_plan(profile,1)),JSON.parse(portable));
    assert.throws(()=>inspected.prepared_hardware_plan(profile,1),/No pending hardware plan/);
    assert.deepEqual(inspected.values(),plain.values());
  } finally {
    inspected.free();
  }
}

// A single frame misses the articulated tail instability under sustained load.
// Drive through the same controls and output sampling as the live player.
function checkHumpback(player) {
  for (const [key,input] of [['ShiftLeft','sprint'],['KeyF','breach']]) {
    player.key('Home',false);
    player.key(key,true);
    for (let i=0;i<150;i++) {
      assert(sample(player,.02).every(Number.isFinite), 'Nonfinite output during ' + input);
    }
    assert.equal(new Map(player.inputs()).get(input),1);
    assert(Math.abs(player.time()-3)<1e-8, input + ' stopped advancing');
    player.key(key,false);
    player.key('Home',true);
    sample(player,0);
  }
}

async function exercise(entry, Player, scratch) {
  const path = join(folder, entry.sha256 + '.rumsim');
  const entity = (entry.hasControls ?? entry.panel != null) ? entry.entity : '';
  const args=[entity,entry.preset,entry.links.length];
  const digest=Buffer.from(entry.sha256,'hex');
  const archive=entry.browser && gunzipSync(await readFile(programs.get(entry.browser.sha256)));
  const player=archive ? Player.prepared(archive,digest,...args) : new Player(await readFile(path),...args);
  try {
    if (entry===inspection) checkPlanning(Player,archive,digest,args,await readFile(path),player);
    const initial = sample(player,0);
    const outputs = player.outputs();
    const inputs = player.inputs();
    const native = await probe(compiler,['sim','serve',path],scratch,entry.positionEnu,{outputs,inputs});
    compare(outputs,initial,native.initial);
    compare(outputs,sample(player,native.time),native.final);
    assert(Math.abs(player.time()-native.time)<1e-8);
    assert.doesNotThrow(() => player.shortcuts());
    player.key('Home',true);
    compare(outputs,sample(player,0),native.initial);
    assert.equal(player.time(),0);
    if (entity==='Humpback' && entry.world==='RumPakStd.Worlds.Ocean.World' && entry.spawn==='offshore') {
      checkHumpback(player);
    }
    return {time:native.time,outputs:outputs.length};
  } finally {
    player.free();
  }
}

const {positionals:[compiler,folder,runtime,...extra],values} = parseArgs({
  allowPositionals:true,
  options:{match:{type:'string'},jobs:{type:'string'},report:{type:'string'}}
});
if (!compiler || !folder || !runtime || extra.length) {
  throw Error('Usage: node packages/lab/check-session-pack.mjs RUMOCA SESSIONS PLAYER [--match REGEX] [--jobs N] [--report FILE]');
}
const match = new RegExp(values.match ?? '.');
let index;
const programs = new Map();
await addSessions((name,asset) => {
  const hash = /^sessions\/([a-f0-9]{64})\.programs$/.exec(name);
  if (hash) programs.set(hash[1],asset.file);
  if (name === 'sessions/index.json') index = JSON.parse(asset.text());
}, folder, runtime);

const {default:init, Player} = await import(pathToFileURL(resolve(runtime,'rumoca_lab.js')));
await init({module_or_path:await readFile(resolve(runtime,'rumoca_lab_bg.wasm'))});
const sites = [];
for (const entry of index.placements) {
  const {world,entity,spawn,sha256} = entry;
  const name = sessionKey(entry);
  if (matchesSession(match,entry)) sites.push({name,world,entity,spawn,fidelity:entry.fidelity?.id ?? 'full',sha256,test:entry});
}
const inspection=sites.find(({test})=>test.browser && test.entity==='F16')?.test;
await checkSessions(sites,values,(entry,directory) => exercise(entry,Player,directory));
