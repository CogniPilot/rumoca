import assert from 'node:assert/strict';
import {readdir, readFile} from 'node:fs/promises';
import {join, resolve, sep} from 'node:path';
import {fileURLToPath} from 'node:url';
import {published, versioned, withVersion} from './site.mjs';

// The viewer files in this package. Each is the package's own, or came from
// the pinned Ocean Web checkout unchanged, or differs from the checkout by
// exactly the edits declared below. The server serves each from here and
// nowhere else.
const [viewerPath, trial] = process.argv.slice(2);
if (!viewerPath || !trial) throw new Error('Usage: node packages/sim/check-shell.mjs OCEAN_CHECKOUT SIM_URL');
const shell = fileURLToPath(new URL('./viewer', import.meta.url));
const pinned = join(resolve(viewerPath), 'viewer');
const base = new URL(trial);
const moved = (await readdir(shell, {recursive: true, withFileTypes: true}))
  .filter(entry => entry.isFile())
  .map(entry => join(entry.parentPath, entry.name).slice(shell.length + 1).split(sep).join('/'))
  .sort();
assert.ok(moved.length > 0, 'the package holds viewer files');
// The files taken from Ocean Web whole: check-viewer-provenance.mjs holds each to the pinned bytes or a named edit.
const imported = new Set(Object.keys(JSON.parse(await readFile(new URL('./viewer-provenance.json', import.meta.url), 'utf8')).files));
// The pages the server composes from a stored page (site.mjs): the entry page.
const composed = new Set(['index.html']);

// Every edit made to a moved file, as text replaced once.
const edits = new Map([
  // The firmware and SITL isolation workers are registered under the address that names the gzip-loading version.
  ["firmware-mode.mjs", [
    ["  const registration = await navigator.serviceWorker.register(new URL('fw/sw.js', base), {scope: new URL('fw/', base).pathname});", "  // ?gz=1 names the worker that fetches the site's gzipped WebAssembly; an older one at fw/sw.js is replaced.\n  const registration = await navigator.serviceWorker.register(new URL('fw/sw.js?gz=1', base), {scope: new URL('fw/', base).pathname});"],
  ]],
  ["sitl/sitl.mjs", [
    ["  if (crossOriginIsolated) { sessionStorage.removeItem('sitl-isolating'); return true; }", "  // The isolation worker that fetches the site's gzipped WebAssembly is registered as sw.js?gz=1; a page under an\n  // older one is isolated but cannot load the site's modules.\n  const current = navigator.serviceWorker?.controller;\n  if (crossOriginIsolated && current && new URL(current.scriptURL).searchParams.get('gz') === '1') { sessionStorage.removeItem('sitl-isolating'); return true; }"],
    ["  await navigator.serviceWorker.register(new URL('sw.js', import.meta.url), {scope: './'});\n  await navigator.serviceWorker.ready;", "  const registration = await navigator.serviceWorker.register(new URL('sw.js?gz=1', import.meta.url), {scope: './'});\n  const worker = registration.installing ?? registration.waiting ?? registration.active;\n  if (worker.state !== 'activated') await new Promise(done => worker.addEventListener('statechange', () => { if (worker.state === 'activated') done(); }));"],
  ]],
  // The folder's isolation workers fetch the site's modules through the site's gzip loader (packages/playground/wasm-gzip.js).
  ['fw/sw.js', [
    ["const scope = new URL('./', self.location).href, root", "// The site publishes its WebAssembly gzipped: fetchModule answers x.wasm from x.wasm.gz.\nimportScripts('../../wasm-gzip.js');\nconst scope = new URL('./', self.location).href, root"],
    ["  event.respondWith(fetch(target, {", "  event.respondWith(self.fetchModule(target, {"],
    ["    if (response.type !== 'basic' || new URL(response.url).origin !== self.location.origin) return Response.error();",
      "    // fetchModule builds a decompressed module's answer itself ('default'), from such a plain same-origin answer.\n"
      + "    if (response.type !== 'default' && (response.type !== 'basic' || new URL(response.url).origin !== self.location.origin)) return Response.error();"],
  ]],
  ['sitl/sw.js', [
    ["self.addEventListener('install'", "// The site publishes its WebAssembly gzipped: fetchModule answers x.wasm from x.wasm.gz.\nimportScripts('../../wasm-gzip.js');\nself.addEventListener('install'"],
    ["  event.respondWith(fetch(request).then(", "  event.respondWith(self.fetchModule(request).then("],
  ]],
  // The name of the application in a message.
  ['fleet-repository-catalog.mjs', [['an Ocean Web', 'a Rumoca Sim']]],
  // The radio plays the library's copy of each recording the library publishes, and turns itself
  // down while a model's sound has priority (model-audio.mjs).
  ['music-radio.mjs', [
    ["    media.src=new URL('./assets/audio/'+track.file,import.meta.url).href;",
      "    // The library publishes the same recordings, so /sim does not publish them again. One track is only here.\n    media.src=new URL((track.file==='Pirate1_Theme1.mp3'?'./assets/audio/':'../library/audio/Music/')+track.file,import.meta.url).href;"],
    ['  let context,gain,render,effects,measure;\n',
      '  let priorityAudio=false;\n  let context,gain,render,effects,measure;\n'],
    ['        level.gain.value=muted?0:volume/100;\n',
      '        level.gain.value=outputVolume();\n'],
    ['  function applyVolume(){gain?.gain.setTargetAtTime(muted?0:volume/100,context.currentTime,.025);}\n',
      '  function outputVolume(){return muted ? 0 : volume/100*(priorityAudio ? .16 : 1);}\n  function applyVolume(ramp=.025){gain?.gain.setTargetAtTime(outputVolume(),context.currentTime,ramp);}\n'],
    ['  return {mount,connectEffects,spectrum(){\n',
      '  return {mount,connectEffects,setPriorityAudio(value){\n    priorityAudio=value;\n    applyVolume(value ? .035 : .22);\n  },spectrum(){\n'],
  ]],
  // The relays and STUN servers are the package's defaults (fleet-defaults.json).
  ['fleet-network.mjs', [
    ["import {mpLog} from './fleet-debug.mjs';\n",
      "import settings from './fleet-defaults.json' with {type:'json'};\nimport {mpLog} from './fleet-debug.mjs';\n"],
    ["export const defaultDiscoveryRelays=Object.freeze([\n  'wss://relay.primal.net','wss://relay.ditto.pub','wss://relay.nostr.net','wss://yabu.me/v2'\n]);\n",
      'export const defaultDiscoveryRelays=Object.freeze(settings.discoveryRelays);\n'],
    ["  stunServers:['stun:stun.l.google.com:19302','stun:stun.cloudflare.com:3478'],\n",
      '  stunServers:settings.stunServers,\n'],
  ]],
  // The ray-traced scene asks which models were spawned (modelica-ray-scene.mjs).
  ['model-spawn.mjs', [
    ['const revealed=new WeakSet();\n',
      'const spawnedModels=new WeakSet();\nconst revealed=new WeakSet();\n'],
    ['\nexport function addSpawnedModel(scene,root,{replaces}={}){\n',
      '\nexport function isSpawnedModel(root){\n  return spawnedModels.has(root);\n}\n\nexport function addSpawnedModel(scene,root,{replaces}={}){\n'],
    ['  scene.add(root);\n',
      '  spawnedModels.add(root);\n  scene.add(root);\n'],
  ]],
  // A page that does not draw with WebGL has no GPU timer.
  ['responsiveness.mjs', [
    ["  const extension=gl.getExtension('EXT_disjoint_timer_query_webgl2');\n",
      "  const extension=gl?.getExtension('EXT_disjoint_timer_query_webgl2');\n"],
  ]],
  // The timing categories are the phases the performance timeline names (gui-actions.mjs).
  ['worker-profile.mjs', [
    ["// Shared wire identifiers for the main thread and model workers.\nexport const timingCategories = Object.freeze({\n  input: 'Setup & inputs', control: 'Control & AI', solve: 'Physics & solvers',\n  waves: 'Water & waves', graphics: 'Graphics & UI', audio: 'Audio',\n  io: 'Readback & network', other: 'Other work',\n});\n",
      "import {timeline} from './gui-actions.mjs';\n\nexport const timingCategories = Object.freeze(Object.fromEntries(\n  timeline.phases.map(({phase, label}) => [phase, label]),\n));\n"],
  ]],
  // A room is named within the page's world.
  ['fleet-room.mjs', [
    ["import {mpLog,", "import {pageWorld,worldChannel} from './worlds.mjs';\nimport {mpLog,"],
    ["export function joinFleetRoom(transport,config,name,callbacks){\n",
      "// The room is named within the page's world, so players in different worlds never share one.\n"
      + "export function joinFleetRoom(transport,config,title,callbacks,world=pageWorld()){\n  const name=worldChannel(world,title);\n"],
  ]],
  // The server directory is kept per world.
  ['fleet-directory.mjs', [
    // The protocol id comes from the world, not from Ocean's vehicle catalog.
    ["import {fleetProtocol} from './fleet-protocol.mjs';\n", ''],
    ["    send({...fleet,protocol:fleetProtocol},only);", "    void protocol.then(id=>send({...fleet,protocol:id},only)).catch(()=>{});"],
    ["import {defaultDiscoveryRelays,fleetNetwork} from './fleet-network.mjs';\n",
      "import {defaultDiscoveryRelays,fleetNetwork} from './fleet-network.mjs';\nimport {pageWorld,worldChannel,worldProtocol} from './worlds.mjs';\n"],
    ["export function observeDirectory({signal,onList,getFleet,onStatus,network=fleetNetwork()}){\n  const topic=",
      "// The directory is kept per world: a page lists and announces only its own world's servers.\n"
      + "export function observeDirectory({signal,onList,getFleet,onStatus,network=fleetNetwork(),world=pageWorld()}){\n  const topic=worldChannel(world,"],
    ["'ocean-web-public-fleets-v1';", "'ocean-web-public-fleets-v1');\n  // A listing carries its world's protocol id, read once when this page announces a server.\n  const protocol=getFleet?worldProtocol(world):undefined;"],
  ]],
]);
function edited(text, path) {
  for (const [from, to] of edits.get(path)) {
    assert.equal(text.split(from).length, 2, path + ' has the text an edit replaces exactly once');
    text = text.replace(from, () => to);
  }
  return text;
}

async function served(path) {
  const response = await fetch(new URL(path, base));
  assert.ok(response.ok, path + ' returned ' + response.status);
  return {source: response.headers.get('x-sim-source'), bytes: Buffer.from(await response.arrayBuffer())};
}

// The server writes the site's version into every module address a page or
// module loads (site.mjs). A file is compared as stored, before that.
const version = /ocean-entry\.mjs\?v=([0-9a-f]{16})"/.exec((await served('ocean.html')).bytes.toString('utf8'))?.[1];
assert.ok(version, 'the Ocean page carries the site version');
// A page or module is served with the site's version in its addresses (site.mjs, withVersion).
const stored = (path, bytes) => versioned(path) ? Buffer.from(withVersion(path, bytes.toString('utf8'), version), 'utf8') : bytes;

const count = {own: 0, unchanged: 0, edited: 0, imported: 0};
for (const path of moved) {
  const here = await readFile(join(shell, path));
  const there = await readFile(join(pinned, path)).catch(() => null);
  if (imported.has(path)) {
    assert.ok(!edits.has(path), path + ' is recorded in viewer-provenance.json, so its edits are named there');
    count.imported++;
  } else if (!there) {
    assert.ok(!edits.has(path), path + ' is not in the pinned checkout, so it has no edits');
    count.own++;
  } else if (edits.has(path)) {
    assert.ok(here.equals(Buffer.from(edited(there.toString('utf8'), path))), path + ' differs from the pinned checkout by its declared edits only');
    count.edited++;
  } else {
    assert.ok(here.equals(there), path + ' is unchanged from the pinned checkout');
    count.unchanged++;
  }
  // A page /sim keeps but does not publish (site.mjs) is not served at all.
  if (!published(path)) {
    assert.equal((await fetch(new URL(path, base))).status, 404, path + ' is not published');
    continue;
  }
  const response = await served(path);
  assert.equal(response.source, 'sim', path + ' is served from this package');
  if (!composed.has(path)) assert.ok(response.bytes.equals(stored(path, here)), path + ' is served as stored');
}
for (const path of ['index.html', 'ocean-entry.mjs', 'fleet.mjs']) assert.ok(imported.has(path), path + ' is this package\'s');
assert.match((await served('ocean.html')).bytes.toString('utf8'), /id="scenario-download"/, 'the Ocean page carries the setup controls');
assert.deepEqual([...edits.keys()].filter(path => !moved.includes(path)), [], 'every declared edit is of a file in this package');
console.log('Shell passed: ' + moved.length + ' files are served only from this package: ' + count.unchanged
  + ' unchanged from the pin, ' + count.edited + ' with declared edits, ' + count.imported + ' taken from Ocean Web, ' + count.own + ' its own.');
