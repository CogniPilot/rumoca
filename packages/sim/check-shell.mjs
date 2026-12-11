import assert from 'node:assert/strict';
import {readdir, readFile} from 'node:fs/promises';
import {join, resolve, sep} from 'node:path';
import {fileURLToPath} from 'node:url';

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

// Every edit made to a moved file, as text replaced once.
const edits = new Map([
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
  // The server directory is kept per world.
  ['fleet-directory.mjs', [
    ["import {defaultDiscoveryRelays,fleetNetwork} from './fleet-network.mjs';\n",
      "import {defaultDiscoveryRelays,fleetNetwork} from './fleet-network.mjs';\nimport {pageWorld,worldChannel} from './worlds.mjs';\n"],
    ["export function observeDirectory({signal,onList,getFleet,onStatus,network=fleetNetwork()}){\n  const topic=",
      "// The directory is kept per world: a page lists and announces only its own world's servers.\n"
      + "export function observeDirectory({signal,onList,getFleet,onStatus,network=fleetNetwork(),world=pageWorld()}){\n  const topic=worldChannel(world,"],
    ["'ocean-web-public-fleets-v1';", "'ocean-web-public-fleets-v1');"],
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
const unversioned = bytes => Buffer.from(bytes.toString('latin1').replaceAll('?v=' + version, ''), 'latin1');

const count = {own: 0, unchanged: 0, edited: 0};
for (const path of moved) {
  const here = await readFile(join(shell, path));
  const there = await readFile(join(pinned, path)).catch(() => null);
  if (!there) {
    assert.ok(!edits.has(path), path + ' is not in the pinned checkout, so it has no edits');
    count.own++;
  } else if (edits.has(path)) {
    assert.ok(here.equals(Buffer.from(edited(there.toString('utf8'), path))), path + ' differs from the pinned checkout by its declared edits only');
    count.edited++;
  } else {
    assert.ok(here.equals(there), path + ' is unchanged from the pinned checkout');
    count.unchanged++;
  }
  const response = await served(path);
  assert.equal(response.source, 'sim', path + ' is served from this package');
  assert.ok(unversioned(response.bytes).equals(here), path + ' is served as stored');
}
for (const path of ['index.html', 'sailing-live.mjs', 'fleet-menu.mjs']) {
  assert.ok(!moved.includes(path), path + ' has not moved');
  assert.equal((await served(path)).source, 'ocean-web', path + ' is served from the pinned checkout');
}
assert.deepEqual([...edits.keys()].filter(path => !moved.includes(path)), [], 'every declared edit is of a file in this package');
console.log('Shell passed: ' + moved.length + ' files are served only from this package: ' + count.unchanged
  + ' unchanged from the pin, ' + count.edited + ' with declared edits, ' + count.own + ' its own.');
