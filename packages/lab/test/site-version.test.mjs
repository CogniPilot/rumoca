// The site's version in module addresses (site.mjs, withVersion): every module
// of this package that a page or module reaches is reached at one address, so a
// browser never loads two copies of it, each with its own state.
import assert from 'node:assert/strict';
import {mkdtemp, readdir, readFile, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {delimiter, join, posix} from 'node:path';
import test from 'node:test';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {cityPage, flatScenes, libraryMusic, librarySounds, oceanPage, published, versioned, withSiteWorker, withVersion} from '../site.mjs';
import {cabinRadioSource} from '../viewer/music-radio.mjs';
import {musicIndex} from '../viewer/session-radio.mjs';

const viewer = fileURLToPath(new URL('../viewer/', import.meta.url));
const version = '0123456789abcdef';
const moduleAddress = /(['"])(\.{1,2}\/[^'"\s?]+\.m?js)(\?[^'"\s]*)?\1/g;
const scriptAddress = /<script\b[^>]*\bsrc="([^"?:]+\.m?js)(\?[^"]*)?"/g;

test('generated JSON imports follow the importing module across deployments',()=>{
  const source="import fleet from './generated/fleet.json' with {type:'json'};\nfetch('./settings.json');";
  const served=withVersion('viewer.mjs',withVersion('viewer.mjs',source,'previous'),'current');
  assert.equal(served,source.replace('fleet.json','fleet.json?v=current'));
});

test('the unpublished tunnel keeps its preview and geometry dependencies out of the site', () => {
  for (const path of ['yru-tunnel.html', 'yru-tunnel.mjs', 'yru-paper-geometry.mjs', 'generated/yru-geometry.mjs']) {
    assert.equal(published(path), false, path);
  }
  assert.equal(published('generated/scene-projections.mjs'), true);
});

test('every published page can register the site worker, and the training panel is no page of the site', async () => {
  const stored = (await readdir(viewer, {recursive: true})).map(path => path.split('\\').join('/'));
  const training = stored.filter(path => /^training\/./.test(path));
  assert.ok(training.includes('training/panel.html'));
  for (const path of training) assert.equal(published(path), false, path);
  const pages = stored.filter(path => path.endsWith('.html') && published(path));
  assert.ok(pages.length > 0, 'the viewer stores pages');
  for (const path of pages) {
    assert.match(withSiteWorker(path, await readFile(viewer + path, 'utf8')), /<script src="(\.\.\/)+coi-serviceworker\.js">/, path);
  }
  assert.throws(() => withSiteWorker('part.html', '<header>Part of a page</header>'), /part\.html has no head/);
});

test('the spatial cabin radio and the music menu share one library recording', async () => {
  const index = JSON.parse(await readFile(new URL(
    '../../../modelica/packs/RumPakStd/Resources/Audio/index.json', import.meta.url)));
  const {file} = index.find(track => track.title === 'Spanish Ladies');
  assert.ok(libraryMusic.includes(file));
  assert.equal(cabinRadioSource(), new URL(file, musicIndex).href);
  assert.equal(cabinRadioSource('blob:local-recording'), 'blob:local-recording');
  assert.equal(cabinRadioSource(undefined), new URL(file, musicIndex).href);
  for (const track of libraryMusic) {
    const old = 'assets/audio/' + posix.basename(track, '.opus') + '.mp3';
    assert.equal(published(old), false, old);
  }
});

test('Ocean preloads the shared water recordings without requesting legacy copies', async t => {
  const {raceAudio} = await import('../viewer/regatta.mjs');
  const requests = [];
  t.mock.method(globalThis, 'fetch', async url => {
    requests.push(url.pathname);
    return new Response(new Uint8Array(1));
  });
  const mixer = raceAudio();
  mixer.preloadWater();
  mixer.preloadWater();
  mixer.dispose();
  const water = librarySounds.filter(s => /\/(hull-|underwater-)/.test(s.library));
  assert.equal(water.length, 4);
  for (const {file,library} of water) {
    assert.equal(published('assets/audio/'+file),false);
    assert.equal(requests.filter(url=>url.endsWith('/library/'+library)).length,1);
  }
  assert.ok(!requests.some(url=>/\/assets\/audio\/(underwater-rumble|hull-(lapping|wash|rush))\./.test(url)));
});

test('Ocean asks only for sounds the site publishes', async t => {
  const {raceAudio} = await import('../viewer/regatta.mjs');
  const requests = [];
  t.mock.method(globalThis, 'fetch', async url => {
    requests.push(url.pathname);
    return new Response(new Uint8Array(1));
  });
  const mixer = raceAudio();
  mixer.preloadWater(true);
  mixer.dispose();
  const named = [...(await readFile(viewer + 'regatta.mjs', 'utf8')).matchAll(/'([\w-]+\.(?:mp3|wav|flac))/g)].map(m => 'assets/audio/' + m[1]);
  const asked = requests.filter(url => url.includes('/assets/audio/')).map(url => url.slice(url.indexOf('assets/audio/')));
  assert.ok(asked.includes('assets/audio/hobie-hull-impact.wav'));
  assert.ok(named.includes('assets/audio/piccard-engine.flac'));
  assert.deepEqual([...asked, ...named].filter(path => !published(path)), []);
});

test('the Ocean asset checkout cannot republish modules replaced by Modelica projections', () => {
  for (const path of ['wreck-cabin-route.mjs', 'wreck-fish.mjs', 'piccard-flood.mjs', 'whale-camera.mjs', 'whale-effects.mjs',
    'assets/swimmer-hulls.json', 'assets/audio/humpback-song-1.mp3', 'assets/audio/humpback-song-2.mp3']) {
    assert.equal(published(path), false, path);
  }
  for (const path of ['wreck-tour.mjs', 'wreck-volume.mjs', 'generated/scene-projections.mjs', 'skin-camera.mjs', 'spray-effects.mjs']) {
    assert.equal(published(path), true, path);
    assert.equal(versioned(path), true, path);
  }
});

test('FMI models use one versioned host and keep their metadata and binaries', () => {
  assert.equal(published('fmi3/OnrTumblehome.mjs'), false);
  for (const extension of ['json','wasm']) {
    assert.ok(published('fmi3/OnrTumblehome.' + extension));
  }
  for (const path of ['fmi3/instance.mjs','fmi3/co-simulation.mjs']) {
    assert.ok(published(path));
    assert.ok(versioned(path));
  }
});

test('a module the package\'s pages and modules import has one address', async () => {
  const files = (await readdir(viewer, {recursive: true})).map(path => path.split('\\').join('/'))
    .filter(path => /\.(html|m?js)$/.test(path) && published(path));
  const addresses = new Map();
  const reach = (from, address, search) => {
    const path = posix.normalize(posix.join(posix.dirname(from), address));
    addresses.set(path, (addresses.get(path) ?? new Set()).add(search ?? ''));
  };
  for (const path of files) {
    const stored = await readFile(viewer + path, 'utf8');
    const served = versioned(path) ? withVersion(path, stored, version) : stored;
    if (path.endsWith('.html')) for (const [, address, search] of served.matchAll(scriptAddress)) reach(path, address, search);
    else for (const [, , address, search] of served.matchAll(moduleAddress)) reach(path, address, search);
  }
  assert.ok(addresses.get('vendor/three.module.mjs')?.size, 'three.js is imported by the package');
  const twice = [...addresses].filter(([, searches]) => searches.size > 1).map(([path, searches]) => path + ' as ' + [...searches].join(' and '));
  assert.deepEqual(twice, [], 'no module is reached at two addresses');
});

// The world table names modules in its JSON, whose addresses withVersion does
// not rewrite: worlds.mjs gives them its own version.
test('a module the world table names has the address its importers use', async () => {
  const folder = await mkdtemp(join(tmpdir(), 'world-modules-'));
  try {
    const module = join(folder, 'named.mjs');
    await writeFile(module, 'export const fleetProtocol = import.meta.url;\n');
    const address = pathToFileURL(module).href;
    const table = {here: {protocol: address, picker: address}};
    for (const search of ['?v=' + version, '']) {
      const worlds = await import('../viewer/worlds.mjs' + search);
      assert.equal(await worlds.worldProtocol('here', table), address + search);
      assert.equal((await worlds.worldPicker('here', table)).fleetProtocol, address + search);
    }
  } finally { await rm(folder, {recursive: true}); }
});

test('the Ocean entry starts after setup and is absent from other worlds', async () => {
  const page = withVersion('ocean.html', await oceanPage(viewer), version);
  const modules = Array.from(page.matchAll(scriptAddress), ([, path]) => posix.basename(path));
  assert.deepEqual(modules.slice(-2), ['setup.mjs', 'ocean-entry.mjs']);
  assert.equal(modules.filter(name => name === 'ocean-entry.mjs').length, 1);
  for (const world of ['city', 'empty']) {
    assert.ok(!(await cityPage(viewer, world)).includes('ocean-entry.mjs'));
  }
});

test('a site with prebuilt views starts no generator for its flat scenes',
  {skip: process.platform === 'win32' && 'the stand-in tools are shell scripts'}, async () => {
  const tools = await mkdtemp(join(tmpdir(), 'sim-tools-'));
  const calls = join(tools, 'calls');
  const path = process.env.PATH;
  try {
    // Stand-ins that record how they were called. A missing generator falls back to cargo.
    for (const name of ['rumoca-lab-codegen', 'cargo']) {
      await writeFile(join(tools, name), '#!/bin/sh\necho ' + name + ' "$@" >> "' + calls + '"\n', {mode: 0o755});
    }
    process.env.PATH = tools + delimiter + path;
    const scenes = flatScenes(true);
    assert.deepEqual(scenes.map(([address]) => address), ['assets/sundancer-320.glb', 'assets/rdd2.glb']);
    assert.deepEqual((await readdir(tools)).sort(), ['cargo', 'rumoca-lab-codegen'], 'prebuilt views are not exported again');
    assert.deepEqual(flatScenes(), scenes);
    assert.equal(await readFile(calls, 'utf8'), 'rumoca-lab-codegen --meshes-only\n', 'otherwise the generator exports them first');
  } finally {
    process.env.PATH = path;
    await rm(tools, {recursive: true, force: true});
  }
});
