import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readdir, readFile, stat} from 'node:fs/promises';
import {join, resolve, sep} from 'node:path';
import {fileURLToPath} from 'node:url';
import {checkoutCommit, librarySourceDigest, requireBuiltFrom} from './runtime-provenance.mjs';
import {citiesSourcePack, withBuiltinLibrary} from '../../modelica/packs/assemble-library.mjs';
import {splitLocators} from './split-files.mjs';
import {addSessions} from './session-pack.mjs';
import {worlds} from './viewer/worlds.mjs';
import {movingCompany} from './moving-company.mjs';
import {modelMetadata} from '../../modelica/packs/model-metadata.mjs';

// What /sim is made of. The development server answers requests from this
// description and the static build writes it out as files, so the two cannot
// differ. Every path is relative to /sim/.

const packageDir = fileURLToPath(new URL('.', import.meta.url));
export const pinnedOcean = 'abbde1a61cb44de3579c8c23f4d504054557f307';
export const oceanRepository = 'https://github.com/CogniPilot/ocean_web.git';

// The folders Ocean Web's build generates: one runtime per system, plain and
// for races, and the shared services. They are not in its checkout.
export const generatedRoots = Object.freeze([
  'world', 'sailing', 'sloop', 'submarine', 'flight', 'motorboat', 'whaler', 'habitat', 'microduck',
  'race-world', 'race-sailing', 'race-sloop', 'race-submarine', 'race-flight', 'race-motorboat',
  'race-whaler', 'race-habitat', 'electrode', 'network-config.json',
]);

// Those folders as Ocean Web published them at the pinned commit, in one
// archive. unpack-generated.mjs refuses an archive with any other digest.
export const generatedArchive = Object.freeze({
  file: 'sim-generated-abbde1a6.tar.gz',
  address: 'https://github.com/CogniPilot/rumoca/releases/download/sim-generated-abbde1a6/sim-generated-abbde1a6.tar.gz',
  sha256: '104ef8eaf08d80e2dad41f54b59c5872666e78743a766bb16491b7c07882c2f6',
});

// The radio's recordings that the library publishes too. The radio plays the
// library's copy (viewer/music-radio.mjs), so /sim does not publish its own.
export const libraryMusic = Object.freeze(['tiki-bar-mixer.mp3', 'moonlight-beach.mp3', 'thief-in-the-night.mp3', 'maccary-bay.mp3',
  'mandeville.mp3', 'secret-of-tiki-island.mp3', 'vibing-over-venus.mp3', 'wholesome.mp3']);

// The model basin's page loads these files of assets/onrt/. The rest of that
// folder is the recorded flow fields of the basin's propeller page, 118 MB,
// which /sim leaves out to keep room under the site's budget (site-size.mjs).
const basinAsset = /^assets\/onrt\/(materials\/|geometry\.bin$|parts\.json$|wake\.json$|rumoca-logo-color\.svg$|(Case3\.12-000|ONRT_1\.1-2)_EFD\.dat$)/;

// A sound the library publishes too, which a module of the viewer loads from
// the library. /sim does not publish the checkout's copy.
export const librarySounds = Object.freeze([
  {file: 'dark-rainy-night.mp3', library: 'audio/Effects/dark-rainy-night.mp3', module: 'regatta.mjs'},
]);

// Not published: the basin's propeller page and the wind tunnel, with their
// data, the recordings and sounds the library publishes, any hidden file, and
// the notices of the 0.10.4 compiler distribution, which /sim does not ship.
const unpublished = [/(^|\/)\./, path => path.startsWith('assets/onrt/') && !basinAsset.test(path), /^assets\/yru-tunnel\//,
  /^assets\/hobie-hulls\.glb$/,
  /^onrt-propeller\.html$/, /^yru-tunnel\.html$/, /^board\/THIRD-PARTY-NOTICES\.txt$/,
  path => [...libraryMusic, ...librarySounds.map(sound => sound.file)].some(file => path === 'assets/audio/' + file)];
export const published = path => !unpublished.some(rule => typeof rule === 'function' ? rule(path) : rule.test(path));

// Rumoca's third-party notices, as `cargo xtask licenses` generates them in
// this repository, published where the viewer's NOTICE names them. Its two
// links are relative to infra/licenses/, so they point at the repository.
const repositoryUrl = 'https://github.com/CogniPilot/rumoca/blob/main/';
async function rumocaNotices() {
  let text = await readFile(join(packageDir, '..', '..', 'infra/licenses/THIRD_PARTY_NOTICES.md'), 'utf8');
  for (const file of ['LICENSE', 'NOTICE']) {
    const from = '](../../' + file + ')';
    if (text.split(from).length !== 2) throw new Error('Rumoca\'s third-party notices changed: the link to ' + file);
    text = text.replace(from, () => '](' + repositoryUrl + file + ')');
  }
  return text;
}

function replaceOnce(text, from, to, what) {
  if (text.split(from).length !== 2) throw new Error('The viewer page changed: ' + what);
  return text.replace(from, () => to);
}

export const simIcon = join(packageDir, '../../assets/brand/rumoca.svg');
export const starterFiles = Object.freeze(['rumoca-tab.svg', 'starter.css', 'performance-timeline.css', 'starter.mjs', 'empty-world.mjs', 'frame-errors.mjs', 'ground-buffers.mjs', 'ground-grid.mjs', 'gui-actions.mjs', 'gui-charts.mjs',
  'empty-world-cameras.json', 'scene-camera.mjs', 'camera-system.mjs', 'presentation-system.mjs',
  'training-camera.mjs', 'entity-picker.mjs', 'model-explorer.mjs', 'model-explorer.css', 'manifest.webmanifest', 'vendor/three.module.mjs', 'vendor/THREE-LICENSE']);

export async function starterPage({coreOnly = false, actorStudio = false, sessions = false} = {}) {
  const html = await readFile(join(packageDir, 'starter.html'), 'utf8');
  const attributes = coreOnly ? ' data-core-only' : (actorStudio ? ' data-actor-studio' : '') +
    (sessions ? ' data-sessions' : '');
  return attributes ? replaceOnce(html, '<body>', '<body' + attributes + '>', 'starter body') : html;
}

// The Ocean page shares the setup controls with the other worlds.
export async function oceanPage(viewer) {
  const controls = await readFile(join(packageDir, 'scenario-controls.html'), 'utf8');
  let page = await readFile(join(viewer, 'index.html'), 'utf8');
  page = replaceOnce(page, '<body>', '<body data-default-runtime="world">', 'body');
  page = replaceOnce(page, '</details></div>\n<div class="entry-actions">', '</details>' + controls + '</div>\n<div class="entry-actions">', 'entry controls');
  page = replaceOnce(page, '</head>', '<link rel="stylesheet" href="./setup.css"><link rel="manifest" href="./manifest.webmanifest"></head>', 'head');
  page = replaceOnce(page, '<script type="module" src="ocean-entry.mjs', '<script type="module" src="./setup.mjs"></script><script type="module" src="ocean-entry.mjs', 'entry module');
  return replaceOnce(page, 'name="ocean-electrode-url" content=""', 'name="ocean-electrode-url" content="./electrode/"', 'electrode address');
}

// The scripts of the Ocean page's scene, which City does not draw.
const oceanSceneScripts = '<script src="propulsion.js"></script><script src="subsea-materials.js"></script>'
  + '<script src="vehicle.js?viewport=2"></script><script src="atmosphere.js?reflection=2"></script><script src="fauna.js"></script>'
  + '<script src="island-landscape.js"></script><script src="bathymetry.js"></script><script src="visuals.js"></script>';

// City's page: the viewer page, so the two worlds share one HUD, its menus,
// panels and startup screen, running City's module in place of the Ocean
// scene's. The HUD's markup has one home, the viewer page, until it becomes a
// module of its own.
export async function cityPage(viewer, world = 'city') {
  const [pack, kind, folder] = worlds[world].model.split('.');
  const title = modelMetadata(join(packageDir, '../../modelica/packs', pack, kind, folder)).name;
  let page = await readFile(join(viewer, 'index.html'), 'utf8');
  page = replaceOnce(page, '<title>Rumoca Sim</title>', '<title>' + title + ' · Rumoca Sim</title>', 'title');
  page = replaceOnce(page, '<body>', '<body data-world="' + world + '">', 'body');
  page = replaceOnce(page, '</head>', '<link rel="stylesheet" href="./worlds/city/city.css"><link rel="stylesheet" href="./model-explorer.css"><link rel="manifest" href="./manifest.webmanifest"></head>', 'head');
  page = replaceOnce(page, 'aria-label="Interactive ocean simulation"', 'aria-label="' + title + ' simulation"', 'canvas label');
  page = replaceOnce(page, oceanSceneScripts, '', 'scene scripts');
  const module = world === 'empty' ? 'empty-entry' : 'city';
  return replaceOnce(page, '<script type="module" src="ocean-entry.mjs?hud=4"></script>',
    '<script type="module" src="./worlds/city/' + module + '.mjs"></script>', 'module');
}

// The pages and modules that carry the site's version in every address they
// load a module or stylesheet from: the pages and modules beside the entry
// page, the board's, every world's, the vendored libraries, SITL's page and
// workers, the two FMI loader modules, and each generated runtime's worker,
// which imports modules of the page. A browser then never mixes modules of two
// deployments, however long it caches a file. A module these import is
// imported by them with the version, so it has one address and one copy. A
// classic script, such as SITL's service worker, keeps its one address.
export const oceanRuntimeWorker = path => /^[^/]+\/ocean-world-worker\.mjs$/.test(path);
export const versioned = path => /^[^/]+\.(html|m?js)$/.test(path) || /^(board|worlds)\/.+\.(html|m?js)$/.test(path)
  || /^(vendor|sitl)\/.+\.(html|mjs)$/.test(path)
  || path === 'fmi3/instance.mjs' || path === 'fmi3/co-simulation.mjs' || oceanRuntimeWorker(path);

export function withVersion(path, text, version) {
  // A runtime's worker: only the page's modules it imports. The files beside it are named by their digests
  // or loaded by its own unversioned siblings, and a module must have one address.
  if (oceanRuntimeWorker(path)) {
    // The pinned worker predates the Modelica ECS World component.
    const indexLoad = 'const index=await (await fetch(new URL(file,base))).json();';
    const adapted = replaceOnce(text, indexLoad,
      'const index=withWorldComponentObservations(await (await fetch(new URL(file,base))).json());',
      'Ocean worker FMI index load');
    return ("import {withWorldComponentObservations} from '../ocean-world-observations.mjs';\n" + adapted)
      .replace(/(['"])(\.\.\/[^'"\s?]+\.m?js)(?:\?[^'"\s]*)?\1/g, '$1$2?v=' + version + '$1');
  }
  return path.endsWith('.html')
    ? text.replace(/(<script\b[^>]*\bsrc=")([^"?]+\.m?js)(?:\?[^"]*)?"/g, '$1$2?v=' + version + '"')
      .replace(/(<link\b[^>]*\bhref=")([^"?:]+\.css)(?:\?[^"]*)?"/g, '$1$2?v=' + version + '"')
    : text.replace(/(['"])(\.{1,2}\/[^'"\s?]+\.m?js)(?:\?[^'"\s]*)?\1/g, '$1$2?v=' + version + '$1');
}

// The site's worker (packages/playground/coi-serviceworker.js) and the gzip
// loader it shares with fw/ and sitl/ (wasm-gzip.js) are published at the
// site's root, the folder above /sim.
export const siteWorker = 'coi-serviceworker.js';
export const siteRootFiles = Object.freeze([siteWorker, 'wasm-gzip.js']);

// fw/ and sitl/ each install a worker of their own, which serves their pages
// and fetches the site's modules through the same gzip loader.
const ownWorker = path => /^(fw|sitl)\//.test(path);

// The worker's script, first in the page: after <head>, or where the head
// begins when the page leaves out its tag.
function withSiteWorker(path, page) {
  const start = /<head\b[^>]*>/i.exec(page) ?? /<html\b[^>]*>/i.exec(page) ?? /<!doctype\b[^>]*>/i.exec(page);
  if (!start) throw new Error(path + ' has no head, html or doctype to register the site worker from.');
  const address = '../'.repeat(path.split('/').length) + siteWorker;
  const at = start.index + start[0].length;
  return page.slice(0, at) + '<script src="' + address + '"></script>' + page.slice(at);
}

async function filesUnder(root, prefix = '') {
  const entries = await readdir(join(root, prefix), {recursive: true, withFileTypes: true});
  return entries.filter(entry => entry.isFile())
    .map(entry => join(entry.parentPath, entry.name).slice(root.length + 1).split(sep).join('/'));
}

// The library MicroDuck's roller runtime, built by build-runtime.mjs from
// RumPakStd.Worlds.Ocean.MicroDuckRollerSystem, takes the place of the pinned
// archive's folder of the same name. The archive's island and flat MicroDuck
// stay until the library has its own geometry for them.
export const libraryMicroduckRollers = 'microduck/rollers/';

// Describes /sim from this package, the pinned Ocean Web checkout, a folder
// holding Ocean Web's generated folders, the folder of runtimes built from the
// library by build-runtime.mjs, published as runtime/, and the library
// MicroDuck's roller runtime, published as microduck/rollers/. Each runtime
// must record that it was built by this checkout from this checkout's library
// source (runtime-provenance.mjs), or the site is refused. `gzipped`
// is the site as Pages serves it, whose WebAssembly is gzipped (build.mjs);
// the development server serves the files as they are stored.
// The list of staged world packs /sim publishes, each under its world's
// folder. A page offers an optional world only when this list names it, so it
// never asks for a pack the site does not hold.
export const stagedPacks = 'packs.json';

// A staged pack, given as WORLD=FOLDER: a world's id and the folder its stager
// wrote (for Coastal Drive, stage-coastal-preview.mjs), which holds pack.json.
export function stagedPack(argument) {
  const match = /^([a-z0-9-]+)=(.+)$/.exec(argument);
  if (!match) throw new Error('A staged pack is WORLD=FOLDER, not ' + argument + '.');
  return [match[1], resolve(match[2])];
}

export async function describeSite({ocean, generated, runtime, microduck, actorStudio, sessions, sessionPlayer, planetShaders, bevyHud, packs = [], gzipped = false}) {
  const checkout = resolve(ocean), viewer = join(checkout, 'viewer');
  const revision = execFileSync('git', ['-C', checkout, 'rev-parse', 'HEAD'], {encoding: 'utf8'}).trim();
  if (revision !== pinnedOcean) throw new Error('Check out Ocean Web ' + pinnedOcean + '.');
  const shell = join(packageDir, 'viewer');
  const entries = new Map();
  const add = (path, entry) => {
    if (published(path)) entries.set(path, entry);
  };

  add('assets/airplane.glb', {source:'sim', file:join(packageDir, '../../examples/assets/models/airplane.glb')});

  // The checkout supplies what has not moved into this package: the prebuilt
  // components its list names, one module its packaging step writes beside
  // them, its assets and its licences folder.
  const listed = [...(await readFile(join(checkout, 'xtask/src/pages-files.txt'), 'utf8')).split('\n').filter(Boolean), 'fish-collision-shapes.mjs'];
  for (const path of [...listed, ...await filesUnder(viewer, 'assets'), ...await filesUnder(viewer, 'licenses')]) {
    add(path, {source: 'ocean-web', file: join(viewer, path)});
  }

  await splitLocators(entries);

  // This package's viewer, its own files and those it took from Ocean Web
  // (viewer-provenance.json), replaces the checkout's file of the same path.
  for (const path of await filesUnder(shell)) add(path, {source: 'sim', file: join(shell, path)});
  add('favicon.svg', {source: 'sim', file: simIcon});
  add('moving-company.json', {source: 'sim', text: async () => JSON.stringify(await movingCompany())});
  const kernels = join(packageDir, '../../modelica/Rumoca/Rendering/Resources/Generated');
  for (const name of await readdir(kernels)) {
    if (name.endsWith('.wgsl')) add('assets/modelica-render/' + name, {source: 'sim', file: join(kernels, name)});
  }
  if (bevyHud) {
    for (const name of ['bevy_scene.js', 'bevy_scene_bg.wasm', 'bevy_hud.js', 'bevy_hud_bg.wasm']) {
      const file = resolve(bevyHud, name);
      if (!(await stat(file)).isFile()) throw new Error('Expected the Bevy viewer asset ' + file);
      add('assets/bevy-hud/' + name, {source: 'sim', file});
    }
  }
  if (planetShaders) {
    for (const shader of ['planet-ray.wgsl', 'planet-air.wgsl']) {
      const file = resolve(planetShaders, shader);
      if (!(await stat(file)).isFile()) throw new Error('Expected the generated Modelica shader ' + file);
      add('assets/modelica-render/' + shader, {source: 'sim', file});
    }
    const weather = resolve(planetShaders, 'weather.wasm');
    if ((await stat(weather).catch(() => null))?.isFile()) add('assets/modelica-render/weather.wasm', {source: 'sim', file: weather});
  }
  add('spawn-pack.json', {source: 'sim', file: join(packageDir, '../../modelica/packs/RumPakStd/spawn-pack.json')});
  await addSessions(add, sessions, sessionPlayer);
  add('index.html', {source: 'sim', text: () => starterPage({actorStudio, sessions})});
  const simulationPage = async world => {
    let page = world === 'ocean' ? await oceanPage(shell) : await cityPage(shell, world);
    if (sessions) page = page.replace('<body ', '<body data-sessions ');
    return bevyHud ? page.replace('<body ', '<body data-bevy-hud="true" ') : page;
  };
  add('ocean.html', {source: 'sim', text: () => simulationPage('ocean')});
  add('city.html', {source: 'sim', text: () => simulationPage('city')});
  add('empty.html', {source: 'sim', text: () => simulationPage('empty')});
  const citiesRuntime = join(resolve(runtime), 'indianapolis', 'manifest.json');
  const hasCities = (await stat(citiesRuntime).catch(error => {
    if (error.code !== 'ENOENT') throw error;
    return null;
  }))?.isFile();
  if (hasCities) add('indianapolis.html', {source: 'sim', text: () => simulationPage('indianapolis')});
  add('purdue-airport.html', {source: 'sim', text: () => simulationPage('purdue-airport')});
  add('board/UPSTREAM-NOTICES.md', {source: 'sim', text: () => rumocaNotices()});

  const folder = resolve(generated);
  for (const root of generatedRoots) {
    const info = await stat(join(folder, root)).catch(() => null);
    if (!info) throw new Error('The generated folder has no ' + root + '.');
    for (const path of info.isFile() ? [root] : await filesUnder(folder, root)) add(path, {source: 'ocean-web-pages', file: join(folder, path)});
  }

  const repository = join(packageDir, '..', '..');
  const built = {rumocaCommit: checkoutCommit(repository), librarySha256: await withBuiltinLibrary(librarySourceDigest)};
  const libraryRuntime = async (folder, published) => {
    const manifest = JSON.parse(await readFile(join(resolve(folder), 'manifest.json'), 'utf8'));
    requireBuiltFrom(manifest, built, 'The runtime in ' + folder);
    for (const path of await filesUnder(resolve(folder))) add(published + path, {source: 'runtime', file: join(resolve(folder), path)});
  };
  await libraryRuntime(runtime, 'runtime/');
  for (const world of hasCities ? ['empty', 'indianapolis'] : ['empty']) {
    const folder = join(resolve(runtime), world);
    const manifest = JSON.parse(await readFile(join(folder, 'manifest.json'), 'utf8'));
    const build = world === 'indianapolis'
      ? {...built, librarySha256: await withBuiltinLibrary(librarySourceDigest, [citiesSourcePack])}
      : built;
    requireBuiltFrom(manifest, build, 'The runtime in ' + folder);
  }
  {
    const world = 'purdue-airport';
    const manifest = await readFile(join(resolve(runtime), world, 'manifest.json'), 'utf8').catch(error => {
      if (error.code !== 'ENOENT') throw error;
      return null;
    });
    if (manifest) requireBuiltFrom(JSON.parse(manifest), built, 'The ' + world + ' runtime');
  }
  for (const path of [...entries.keys()]) if (path.startsWith(libraryMicroduckRollers)) entries.delete(path);
  await libraryRuntime(microduck, libraryMicroduckRollers);
  if (actorStudio) {
    const studio = resolve(actorStudio);
    for (const artifact of ['world-actor.mjs', 'pedestrian/manifest.json', 'actor-surface/manifest.json',
      'Momentum/Person.glb', 'Momentum/NOTICE.md', 'Momentum/LICENSE.txt']) {
      if (!(await stat(join(studio, artifact)).catch(() => null))?.isFile())
        throw new Error('The Character Studio bundle is missing ' + artifact + '.');
    }
    for (const path of await filesUnder(studio)) add('actor-studio/' + path, {source: 'actor-studio', file: join(studio, path)});
  }
  const staged = [];
  for (const [world, folder] of packs) {
    if (staged.includes(world)) throw new Error('The ' + world + ' pack is staged twice.');
    // A pack has a folder of its own: it never replaces a file the site publishes.
    if ([...entries.keys()].some(path => path === world || path.startsWith(world + '/'))) {
      throw new Error('The ' + world + ' pack would replace files /sim publishes.');
    }
    await stat(join(folder, 'pack.json')).catch(() => { throw new Error('The ' + world + ' pack in ' + folder + ' has no pack.json.'); });
    for (const path of await filesUnder(folder)) add(world + '/' + path, {source: 'pack', file: join(folder, path)});
    staged.push(world);
  }
  add(stagedPacks, {source: 'sim', text: () => JSON.stringify(staged.sort())});

  // The version is a digest of everything published: the bytes of this
  // package's and the checkout's files, and the pinned archive's digest with
  // the names and sizes of the generated files. Not every generated file
  // carries a digest in its name, so a newly pinned archive changes the
  // version even when its files keep their names and sizes.
  const digest = createHash('sha256').update(generatedArchive.sha256).update('\0');
  for (const path of [...entries.keys()].sort()) {
    const entry = entries.get(path);
    digest.update(path).update('\0');
    if (entry.source === 'ocean-web-pages') digest.update(String((await stat(entry.file)).size));
    else digest.update(await contentOf(entry));
    digest.update('\0');
  }
  const version = digest.digest('hex').slice(0, 16);
  for (const [path, entry] of entries) {
    if (!versioned(path)) continue;
    entries.set(path, {source: entry.source, unversioned: entry,
      text: async () => withVersion(path, (await contentOf(entry)).toString('utf8'), version)});
  }
  // In the published site every page registers the site's worker before it
  // loads anything else: the site publishes its WebAssembly gzipped, and the
  // worker decompresses it. The worker's address carries no version, so every
  // page of the site, and the playground, registers the one same script.
  for (const [path, entry] of gzipped ? entries : []) {
    if (!path.endsWith('.html') || path === 'index.html' || ownWorker(path)) continue;
    entries.set(path, {source: entry.source, unversioned: entry.unversioned,
      text: async () => withSiteWorker(path, (await contentOf(entry)).toString('utf8'))});
  }

  return {
    version,
    // The checkout's copy of a recording or sound the library is relied on for.
    pinnedAudio: file => join(viewer, 'assets/audio', file),
    paths: () => [...entries.keys()].sort(),
    // The entry for a path, with a directory address meaning its index page.
    entry(path) {
      return entries.get(path === '' || path.endsWith('/') ? path + 'index.html' : path) ?? null;
    },
  };
}

// An entry's bytes.
export async function contentOf(entry) {
  if (entry.bytes) return entry.bytes();
  return entry.file ? readFile(entry.file) : Buffer.from(await entry.text(), 'utf8');
}
