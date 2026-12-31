import assert from 'node:assert/strict';
import {readdir, readFile} from 'node:fs/promises';
import {basename, join, resolve, sep} from 'node:path';
import {fileURLToPath} from 'node:url';
import {published, versioned, withVersion} from './site.mjs';
import {prepareInstance} from './viewer/fmi3/instance.mjs';

// The viewer files in this package. Each is the package's own, or came from
// the pinned Ocean Web checkout unchanged, or differs from the checkout by
// exactly the edits declared below. The server serves each from here and
// nowhere else.
const [viewerPath, trial] = process.argv.slice(2);
if (!viewerPath || !trial) throw new Error('Usage: node packages/lab/check-shell.mjs OCEAN_CHECKOUT SIM_URL');
const shell = fileURLToPath(new URL('./viewer', import.meta.url));
const pinned = join(resolve(viewerPath), 'viewer');
const base = new URL(trial);
const moved = (await readdir(shell, {recursive: true, withFileTypes: true}))
  .filter(entry => entry.isFile())
  .map(entry => join(entry.parentPath, entry.name).slice(shell.length + 1).split(sep).join('/'))
  .sort();
assert.ok(moved.length > 0, 'the package holds viewer files');
// The files taken from Ocean Web whole: check-viewer-provenance.mjs holds each to the pinned bytes or a named edit.
const provenance = JSON.parse(await readFile(new URL('./viewer-provenance.json', import.meta.url), 'utf8'));
const imported = new Set(Object.keys(provenance.files));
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
  ['fleet-repository-catalog.mjs', [['an Ocean Web', 'a Rumoca Lab']]],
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
    // The reveal's clock and span are the Modelica scene projections' (generated/scene-projections.mjs), and its
    // shader is bound by threeMaterials (surface-appearance.mjs): the file keeps no shader text of its own.
    ['// Register the visual root separately from scenery, camera targets and collision meshes.\n',
      "import {threeMaterials} from './surface-appearance.mjs';\n"
      + "import {revealClock,revealSpan} from './generated/scene-projections.mjs';\n"
      + '\n'
      + '// Register the visual root separately from scenery, camera targets and collision meshes.\n'],
    // The cue is the library's recording, which the site publishes once (librarySounds, site.mjs).
    ["const spawnCue=new URL('./assets/audio/magic-smite.mp3',import.meta.url);\n",
      "const spawnCue=new URL('../library/audio/Effects/magic-smite.opus',import.meta.url);\n"],
    ['const scanDuration=900;\n',
      'const scan=revealClock(0,0,0);\n'],
    ['  const offset=previous?.playhead??previous?.offset??(removing?scanDuration:0);\n',
      '  const offset=previous?.playhead??previous?.offset??(removing?scan.durationMs:0);\n'],
    ['    const base=bounds.min[upAxis]-origin[upAxis],height=Math.max(.01,bounds.max[upAxis]-bounds.min[upAxis]);\n',
      '    const initial=origin[upAxis],low=bounds.min[upAxis],high=bounds.max[upAxis];\n'],
    ['    const uniforms={scanUpper:{value:0},scanLower:{value:0},scanHeight:{value:height},scanTime:{value:0}};\n',
      '    const uniforms={scanAxis:{value:up},scanUpper:{value:0},scanLower:{value:0},scanHeight:{value:0},scanTime:{value:0}};\n'],
    ["        if(!shader.vertexShader.includes('#include <project_vertex>')||!shader.fragmentShader.includes('#include <opaque_fragment>'))return;\n"
      + '        Object.assign(shader.uniforms,uniforms);\n'
      + "        shader.vertexShader='varying float spawnLevel;\\n'+shader.vertexShader.replace('#include <project_vertex>',`#include <project_vertex>\n"
      + '          vec4 spawnPosition=vec4(transformed,1.);\n'
      + '          #ifdef USE_BATCHING\n'
      + '            spawnPosition=batchingMatrix*spawnPosition;\n'
      + '          #endif\n'
      + '          #ifdef USE_INSTANCING\n'
      + '            spawnPosition=instanceMatrix*spawnPosition;\n'
      + '          #endif\n'
      + '          spawnLevel=(modelMatrix*spawnPosition).${upAxis};`);\n'
      + "        shader.fragmentShader='varying float spawnLevel; uniform float scanUpper, scanLower, scanHeight, scanTime;\\n'+\n"
      + "          shader.fragmentShader.replace('#include <opaque_fragment>',(wire?`\n"
      + '            float scanDistance=(scanUpper-spawnLevel)/scanHeight;\n'
      + '            float band=1.-smoothstep(.006,.09,scanDistance);\n'
      + '            float bands=.5+.5*cos((spawnLevel-scanLower)/scanHeight*246.+scanTime*13.);\n'
      + '            float pulse=.88+.12*sin(scanTime*61.);\n'
      + '            outgoingLight=mix(vec3(1.,.046,.002),vec3(1.,.90,.37),band)*(.64+.36*bands)*pulse;\n'
      + '            diffuseColor.a=.74+.26*band;`:`\n'
      + '            float hotEdge=1.-smoothstep(0.,.023,(scanLower-spawnLevel)/scanHeight);\n'
      + "            outgoingLight+=hotEdge*vec3(1.,.37,.028);`)+'\\n#include <opaque_fragment>');\n",
      '        threeMaterials.bindReveal(shader,uniforms,wire);\n'],
    ['    // The wire frontier traverses the height in 0.6 s. The surface follows 0.3 s behind it.\n'
      + '    const rise=t=>1-(1-Math.max(0,Math.min(1,t/.6)))**2;\n',
      ''],
    ['        const bottom=roots[0].getWorldPosition(origin)[upAxis]+base-height*.01,span=height*1.02;\n'
      + '        wireTop.constant=bottom+span*rise(t);\n'
      + '        solidTop.constant=bottom+span*rise(t-.3);\n'
      + '        wireBottom.constant=-solidTop.constant;\n',
      '        const span=revealSpan(low,high,initial,roots[0].getWorldPosition(origin)[upAxis],t);\n'
      + '        wireTop.constant=span.wireTop;\n'
      + '        solidTop.constant=span.solidTop;\n'
      + '        wireBottom.constant=span.wireBottom;\n'
      + '        uniforms.scanHeight.value=span.height;\n'],
    ['    effect?.update(.45);\n',
      '    effect?.update(scan.midpoint);\n'],
    ['      const elapsed=now-entry.start;\n'
      + '      const playhead=(entry.offset??0)+(entry.removing?-elapsed:elapsed);\n'
      + '      if(entry.removing?playhead<=0:playhead>=scanDuration){\n',
      '      const clock=revealClock(now-entry.start,entry.offset??0,entry.removing?1:0);\n'
      + '      if(clock.finished>0){\n'],
    ['      entry.playhead=playhead;\n'
      + '      entry.effect.update(playhead/1000);\n',
      '      entry.playhead=clock.playheadMs;\n'
      + '      entry.effect.update(clock.seconds);\n'],
  ]],
  // The grid's neighbours and a hull section's edges are the Modelica scene projections' (generated/scene-projections.mjs).
  ['physics-geometry.mjs', [
    ["export const surfaceGridColor='#d8faff';\n",
      "import {hullEdge,hullGrid,hullLayout} from './generated/scene-projections.mjs';\n"
      + '\n'
      + "export const surfaceGridColor='#d8faff';\n"],
    ['  for(let row=0;row<rows;row++)for(let column=0;column<columns;column++){\n'
      + '    const i=row*columns+column;\n'
      + '    if(column+1<columns)edge(i,i+1,row);\n'
      + '    if(row+1<rows){\n'
      + '      edge(i,i+columns,column);\n'
      + '      if(diagonals&&column+1<columns)edge(i,i+columns+1,-1);\n'
      + '    }\n',
      '  for(let i=0;i<columns*rows;i++){\n'
      + '    const {row,column,across,along,diagonal}=hullGrid(columns,rows,i,Number(diagonals));\n'
      + '    if(across>=0)edge(i,across,row);\n'
      + '    if(along>=0)edge(i,along,column);\n'
      + '    if(diagonal>=0)edge(i,diagonal,-1);\n'],
    ['export function forEachHullSectionEdge(stations,fractions,section,offset,edge){\n',
      'const {levels}=hullLayout(0);\n'
      + 'export function forEachHullSectionEdge(stations,fractions,section,offset,edge){\n'],
    ['  for(const side of [-1,1])for(let level=0;level<3;level++){\n'
      + '    edge(x,offset+side*beam*fractions[level],stations[i+2+level],\n'
      + '      offset+side*beam*fractions[level+1],stations[i+3+level]);\n',
      '  for(const port of [false,true])for(let level=0;level<levels-1;level++){\n'
      + '    const pair=hullEdge(offset,beam,fractions[level],fractions[level+1]);\n'
      + '    edge(x,port?pair.portA:pair.starboardA,stations[i+2+level],\n'
      + '      port?pair.portB:pair.starboardB,stations[i+3+level]);\n'],
    ['  edge(x,offset-beam,stations[i+5],offset+beam,stations[i+5]);\n',
      '  const top=hullEdge(offset,beam,1,1);\n'
      + '  edge(x,top.starboardA,stations[i+5],top.portA,stations[i+5]);\n'],
  ]],
  // A page that does not draw with WebGL has no GPU timer.
  ['responsiveness.mjs', [
    ["  const extension=gl.getExtension('EXT_disjoint_timer_query_webgl2');\n",
      "  const extension=gl?.getExtension('EXT_disjoint_timer_query_webgl2');\n"],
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

const contacts = JSON.parse((await served('ocean-contacts.json')).bytes);
assert.equal(contacts.diverBind.bones.length, 22);
assert.equal(contacts.diverSkin.triangles.length, 7984);
assert.equal(contacts.pieces.length, 19);
assert.equal(contacts.pivots.length, 6);
assert.equal(contacts.sharkSegments.length, 6);
for (const path of [...Object.keys(provenance.contactData), 'bathymetry.js', 'shore-motion.mjs']) {
  assert.equal((await fetch(new URL(path, base))).status, 404, path + ' was replaced by a JSON asset');
}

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
// Exercise every direct reactor the pinned site publishes. Each factory
// supplies independent training lanes even for single-instance reactors.
const manifest = await readFile(join(viewerPath, 'xtask/src/pages-files.txt'), 'utf8');
const reactors = manifest.split('\n').filter(path => /^fmi3\/[^/]+\.wasm$/.test(path));
assert.ok(reactors.length, 'the Ocean Web manifest names direct FMI reactors');
const read = (url, options) => fetch(new URL('fmi3/' + basename(url.pathname), base), options);
for (const path of reactors) {
  const name = basename(path, '.wasm');
  const wrapper = new URL('fmi3/' + name + '.mjs', base);
  assert.equal((await fetch(wrapper)).status, 404, name + ' uses the shared loader');
  const create = await prepareInstance(name, read, true);
  const first = await create({}), second = await create({});
  first.advance(.001);
  assert.deepEqual(first.getMany(['time']), [.001], name + ' advances');
  assert.equal(second.get('time'), 0, name + ' has independent training lanes');
  first.close();
  second.close();
}
assert.match((await served('ocean.html')).bytes.toString('utf8'), /id="scenario-download"/, 'the Ocean page carries the setup controls');
assert.deepEqual([...edits.keys()].filter(path => !moved.includes(path)), [], 'every declared edit is of a file in this package');
console.log('Shell passed: ' + moved.length + ' files are served only from this package: ' + count.unchanged
  + ' unchanged from the pin, ' + count.edited + ' with declared edits, ' + count.imported + ' taken from Ocean Web, ' + count.own + ' its own.');
