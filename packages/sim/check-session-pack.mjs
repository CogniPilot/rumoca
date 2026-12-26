// Exercise the artifacts published by addSessions on the CLI and browser execution backends.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {checkSessions} from './session-matrix.mjs';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {parseArgs} from 'node:util';
import {addSessions} from './session-pack.mjs';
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

async function exercise(entry, Player, scratch) {
  const path = join(folder, entry.sha256 + '.rumsim');
  const gui = entry.panel ? JSON.stringify(entry.panel) : '';
  const player = new Player(await readFile(path), gui, entry.preset, entry.links.length);
  try {
    const initial = sample(player,0);
    const outputs = player.outputs();
    const inputs = JSON.parse(player.inputs());
    const native = await probe(compiler,['sim','serve',path],scratch,entry.positionEnu,{outputs,inputs});
    compare(outputs,initial,native.initial);
    compare(outputs,sample(player,native.time),native.final);
    assert(Math.abs(player.time()-native.time)<1e-8);
    assert.doesNotThrow(() => JSON.parse(player.shortcuts()));
    player.key('Home',true);
    compare(outputs,sample(player,0),native.initial);
    assert.equal(player.time(),0);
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
  throw Error('Usage: node packages/sim/check-session-pack.mjs RUMOCA SESSIONS PLAYER [--match REGEX] [--jobs N] [--report FILE]');
}
const match = new RegExp(values.match ?? '.');
let index;
await addSessions((name,asset) => {
  if (name === 'sessions/index.json') index = JSON.parse(asset.text());
}, folder, runtime);

const {default:init, Player} = await import(pathToFileURL(resolve(runtime,'rumsim_session.js')));
await init({module_or_path:await readFile(resolve(runtime,'rumsim_session_bg.wasm'))});
const sites = [];
for (const entry of index.placements) {
  const {world,entity,spawn,sha256} = entry;
  const name = [world,entity,spawn].join('/');
  if (match.test(name)) sites.push({name,world,entity,spawn,sha256,test:entry});
}
await checkSessions(sites,values,(entry,directory) => exercise(entry,Player,directory));
