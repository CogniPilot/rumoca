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
  // The radio plays the library's copy of each recording the library publishes.
  ['music-radio.mjs', [["    media.src=new URL('./assets/audio/'+track.file,import.meta.url).href;",
    "    // The library publishes the same recordings, so /sim does not publish them again. One track is only here.\n    media.src=new URL((track.file==='Pirate1_Theme1.mp3'?'./assets/audio/':'../library/audio/Music/')+track.file,import.meta.url).href;"]]],
  // A room is named within the page's world.
  ['fleet-room.mjs', [
    ["import {mpLog,", "import {pageWorld,worldChannel} from './worlds.mjs';\nimport {mpLog,"],
    ["export function joinFleetRoom(transport,config,name,callbacks){\n",
      "// The room is named within the page's world, so players in different worlds never share one.\n"
      + "export function joinFleetRoom(transport,config,title,callbacks,world=pageWorld()){\n  const name=worldChannel(world,title);\n"],
  ]],
  // The picker serves every world: what it asks a world for, it asks through the world table.
  ['fleet-menu.mjs', [
    ["import {fleetProtocol} from './fleet-protocol.mjs';\nimport {harborMap} from './harbor-map.mjs';\nimport {chartNavigation} from './harbor-map-input.mjs';\n"
      + "import {vehicleCatalog} from './vehicle-catalog.mjs';\nimport {fixedSpawnPoints} from './spawn-sites.mjs';\n",
      "import {launchAddress,pageWorld,worldPicker,worldProtocol,worldRooms,worlds} from './worlds.mjs';\n"],
    // Each world's protocol id and its own spawn points and map, read before the picker opens.
    ["  const world=$('worldType'),oceanVehicles=[...vehicles.options],tumblehome=new Option(vehicleCatalog.onrt.label,vehicleCatalog.onrt.id);\n",
      "  const world=$('worldType'),protocols={},pickers={};\n"
      + "  for(const id of Object.keys(worlds)){if(worldRooms(id))protocols[id]=await worldProtocol(id);pickers[id]=await worldPicker(id);}\n"
      + "  const protocol=()=>protocols[world.value],rooms=()=>worldRooms(world.value),elsewhere=()=>pageWorld()!==world.value;\n"],
    ["    const points=fixedSpawnPoints(vehicles.value),previous=spawn.value;\n    mapped=world.value==='ocean'?points.filter(p=>Number.isFinite(p.x)&&Number.isFinite(p.y)):[];\n"
      + "    const options=points.map(p=>new Option(p.label,p.id));\n"
      + "    if(multi&&vehicles.value==='sub')options.push(new Option('Choose a cruiser hoist in this fleet…','choose-hoist'));\n"
      + "    if(multi&&vehicles.value==='diver')options.push(new Option('Dive alongside a cruiser in this fleet…','choose-hoist'));\n",
      "    const points=pickers[world.value].spawnPoints?.(vehicles.value,multi)??[],previous=spawn.value;\n"
      + "    mapped=points.filter(p=>Number.isFinite(p.x)&&Number.isFinite(p.y));\n"
      + "    const options=points.map(p=>new Option(p.label,p.id));\n"],
    ["      map=harborMap(canvas,null,null,null,undefined,mapLifetime.signal);\n      chartNavigation(canvas,map,id=>{mapChoice.value=id;drawMap();},mapLifetime.signal);\n",
      "      map=pickers[world.value].map(canvas,id=>{mapChoice.value=id;drawMap();},mapLifetime.signal);\n"],
    ["  let multi,discovery,rows=[],busy=false,inviteFull=false,oceanVehicle=vehicles.value;", "  let multi,discovery,rows=[],busy=false,inviteFull=false;"],
    ["rows.find(row=>!row.id&&row.protocol===fleetProtocol&&row.count<10)", "rows.find(row=>!row.id&&row.protocol===protocol()&&row.count<10)"],
    // A room in a world on another page is joined there, so its password is asked for there.
    ["    const host=choice()==='host',locked=host?access.value==='private':privateRoom(target.room);",
      "    const host=choice()==='host',locked=!elsewhere()&&(host?access.value==='private':privateRoom(target.room));"],
    ["    const differentVersion=!host&&listed&&listed.protocol!==fleetProtocol;", "    const differentVersion=!host&&listed&&listed.protocol!==protocol();"],
    ["    }else launch.textContent=world.value==='basin'?'Open model basin':world.value==='tunnel'?'Open wind tunnel':'Start simulation';\n    const chooseSpawn=world.value==='ocean'&&mapped.length>0;",
      "    }else launch.textContent='Start simulation';\n    const chooseSpawn=mapped.length>0;"],
    ["    vehicles.hidden=world.value==='tunnel';\n    dialog.querySelector('label[for=\"vehicleType\"]').hidden=vehicles.hidden;\n    vehicles.disabled=busy||vehicles.hidden;\n    $('entryModelTraining').hidden=vehicles.hidden;\n",
      "    vehicles.disabled=busy;\n"],
    ["    $('pickFleet').disabled=busy||world.value!=='ocean';", "    $('pickFleet').disabled=busy||!rooms();"],
    ["        radio.disabled=count===10||entry.protocol!==fleetProtocol;", "        radio.disabled=count===10||entry.protocol!==protocol();"],
    ["        row.insertCell().textContent=entry.protocol!==fleetProtocol?", "        row.insertCell().textContent=entry.protocol!==protocol()?"],
    // The list is the selected world's directory.
    ["    observeDirectory({signal,onList:", "    observeDirectory({signal,world:world.value,onList:"],
    ["    discovery?.abort();multi=requested&&world.value==='ocean';listSpawns();\n    for(const option of world.options)if(option.value!=='ocean')option.disabled=multi;\n",
      "    discovery?.abort();multi=requested&&rooms();listSpawns();\n"],
    ["  world.onchange=()=>{\n    if(world.value==='basin'){\n      if(oceanVehicles.includes(vehicles.selectedOptions[0]))oceanVehicle=vehicles.value;\n      vehicles.replaceChildren(tumblehome);\n"
      + "    }else if(!oceanVehicles.includes(vehicles.selectedOptions[0])){\n      vehicles.replaceChildren(...oceanVehicles);vehicles.value=oceanVehicle;\n    }\n"
      + "    $('basinInfo').hidden=world.value!=='basin';mode(multi);\n  };\n",
      "  world.onchange=()=>{directoryRows=[];serviceRows=[];mode(multi);};\n"],
    // A world on another page starts there, alone or in the chosen room.
    ["    if(!multi){dialog.close();finish({world:world.value,vehicle,spawnPoint:spawn.value});return;}",
      "    if(!multi){\n      if(elsewhere()){location.assign(launchAddress(world.value,vehicle,spawn.value));return;}\n      dialog.close();finish({world:world.value,vehicle,spawnPoint:spawn.value});return;\n    }"],
    ["    if(privateRoom(target.room)&&!password.value){",
      "    if(elsewhere()){\n      location.assign(launchAddress(world.value,vehicle,spawnPoint,{room:target.room,fleet:target.fleet,name:target.named?.name,host:target.named?.host}));\n      return;\n    }\n"
      + "    if(privateRoom(target.room)&&!password.value){"],
    // A preview-only vehicle (data-solo, set in sailing-live.mjs) runs alone: rooms are offered only
    // for a vehicle that can join one, and choosing such a vehicle while in a room returns to solo.
    ["rooms=()=>worldRooms(world.value),elsewhere=()=>pageWorld()!==world.value;",
      "rooms=()=>worldRooms(world.value)&&!vehicles.selectedOptions[0]?.dataset.solo,\n    elsewhere=()=>pageWorld()!==world.value;"],
    ["  vehicles.onchange=()=>{\n    listSpawns();update();",
      "  vehicles.onchange=()=>{\n    if(multi&&!rooms()){mode(false);return;}\n    listSpawns();update();"],
    // A coastal world staged with the site (worlds.mjs, stagedCoastalWorld) joins the world picker. On a page
    // without setup controls it brings its own vehicle list, and ?choose=<its id> opens the picker on it.
    ["import {launchAddress,pageWorld,worldPicker,", "import {launchAddress,pageWorld,stagedCoastalWorld,worldPicker,"],
    ["pickers[id]=await worldPicker(id);}\n",
      "pickers[id]=await worldPicker(id);}\n"
      + "  const coastal=await stagedCoastalWorld();\n  const hasSetup=Boolean($('scenario-status'));\n"
      + "  if(coastal&&![...world.options].some(option=>option.value===coastal.id))world.add(new Option(coastal.name,coastal.id));\n"
      + "  if(coastal&&!hasSetup){\n    const worldLabel=dialog.querySelector('label[for=\"worldType\"]');\n"
      + "    dialog.querySelector('label[for=\"vehicleType\"]').before(worldLabel,world);\n  }\n"
      + "  const localVehicles=[...vehicles.options];\n  function switchVehicles(){\n    if(hasSetup||!coastal)return;\n"
      + "    if(world.value===coastal.id){\n"
      + "      vehicles.replaceChildren(...Object.entries(coastal.labels).map(([id,label])=>new Option(label,id)));\n"
      + "    }else if(vehicles.options[0]?.value==='defender-110')vehicles.replaceChildren(...localVehicles);\n  }\n"],
    ["  world.onchange=()=>{directoryRows=[];", "  world.onchange=()=>{switchVehicles();directoryRows=[];"],
    ["  mode(invited||url.searchParams.get('menu')==='fleet');",
      "  if(coastal&&url.searchParams.get('choose')===coastal.id)world.value=coastal.id;\n  switchVehicles();\n"
      + "  mode(invited||url.searchParams.get('menu')==='fleet');"],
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
  // The frame-time panel names the three slowest draw stages, and bow spray is counted with the waves.
  ['performance-hud.mjs', [
    ["'foam and caustics':'waves',", "'bow spray':'waves','foam and caustics':'waves',"],
    ['  <div class="frame-segments" aria-hidden="true"></div>\n',
      '  <div class="frame-segments" aria-hidden="true"></div>\n  <small data-frame-stages></small>\n'],
    ["  const frameTotal=panel.querySelector('[data-frame-total]');\n",
      "  const frameTotal=panel.querySelector('[data-frame-total]');\n  const frameStages=panel.querySelector('[data-frame-stages]');\n"],
    ["    if(frameTotal.textContent!==label)frameTotal.textContent=label;\n",
      "    if(frameTotal.textContent!==label)frameTotal.textContent=label;\n"
      + "    const stages=draw?.stages.filter(stage=>stage.wallMs>=.1)\n      .sort((a,b)=>b.wallMs-a.wallMs).slice(0,3)\n"
      + "      .map(stage=>stage.name+' '+ms(stage.wallMs)).join(' · ')??'';\n"
      + "    if(frameStages.textContent!==stages)frameStages.textContent=stages;\n"],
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
const version = /sailing-live\.mjs\?v=([0-9a-f]{16})"/.exec((await served('index.html')).bytes.toString('utf8'))?.[1];
assert.ok(version, 'the entry page carries the site version');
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
for (const path of ['index.html', 'sailing-live.mjs', 'fleet.mjs']) assert.ok(imported.has(path), path + ' is this package\'s');
assert.match((await served('index.html')).bytes.toString('utf8'), /id="scenario-download"/, 'the entry page carries the setup controls');
assert.deepEqual([...edits.keys()].filter(path => !moved.includes(path)), [], 'every declared edit is of a file in this package');
console.log('Shell passed: ' + moved.length + ' files are served only from this package: ' + count.unchanged
  + ' unchanged from the pin, ' + count.edited + ' with declared edits, ' + count.imported + ' taken from Ocean Web, ' + count.own + ' its own.');
