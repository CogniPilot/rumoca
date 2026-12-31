import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readdir, readFile, stat} from 'node:fs/promises';
import {join, resolve, sep} from 'node:path';
import {fileURLToPath} from 'node:url';
import {checkoutCommit, librarySourceDigest, requireBuiltFrom} from './runtime-provenance.mjs';
import {citiesSourcePack, withBuiltinLibrary} from '../../infra/modelica_models/assemble-library.mjs';
import {splitLocators, splitRecorded} from './split-files.mjs';
import {sessionFiles} from './session-files.mjs';
import {addSpeech} from './speech-pack.mjs';
import {addSessions} from './session-pack.mjs';
import {buildScene, generateViews} from './build-weather-runtime.mjs';
import hosts from './viewer/world-hosts.json' with {type:'json'};
import provenance from './viewer-provenance.json' with {type:'json'};
import audioIndex from '../../modelica/packs/RumPakStd/Resources/Audio/index.json' with {type:'json'};
import {movingCompany} from './moving-company.mjs';
import {withheldPath} from './withheld-data.mjs';
import {modelMetadata} from '../../infra/modelica_models/model-metadata.mjs';

// What /sim is made of. The development server answers requests from this
// description and the static build writes it out as files, so the two cannot
// differ. Every path is relative to /sim/.

const packageDir = fileURLToPath(new URL('.', import.meta.url));
// The sky's files. `kernelRecord` names the planetary kernel.
const kernelRecord = 'de440s.json';
export const astronomyFiles = Object.freeze(['starmap.png', 'hipparcos.bin', kernelRecord, 'de440s.bsp', 'README.md']);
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

// Both radio layouts and the spatial cabin speaker use the pack's Opus library.
export const libraryMusic = Object.freeze(audioIndex.filter(t=>t.genre && t.file.startsWith('Music/')).map(t=>t.file));
const replacedMusic = new Set(libraryMusic.map(file=>'assets/audio/'+file.slice(6).replace(/\.opus$/,'.mp3')));

// The model basin's page loads these files of assets/onrt/. The rest of that
// folder is the recorded flow fields of the basin's propeller page, 118 MB,
// which /sim leaves out to keep room under the site's budget (site-size.mjs),
// and the basin's measured trial records (*_EFD.dat), which are not
// redistributed (.github/scripts/withheld-data.test.mjs).
const basinAsset = /^assets\/onrt\/(materials\/|geometry\.bin$|parts\.json$|wake\.json$|rumoca-logo-color\.svg$)/;

// A sound the library publishes too, which a module of the viewer loads from
// the library. /sim does not publish the checkout's copy.
export const librarySounds = Object.freeze([
  {file: 'magic-smite.mp3', library: 'audio/Effects/magic-smite.opus', module: 'model-spawn.mjs', converted: true},
  {file: 'underwater-rumble.flac', library: 'audio/Effects/underwater-rumble.opus', module: 'regatta.mjs', converted: true},
  ...['dark-rainy-night','hull-lapping','hull-wash','hull-rush'].map(name => ({
    file: name+'.mp3', library: 'audio/Effects/'+name+'.opus', module: 'regatta.mjs', converted: true,
  })),
]);

// Not published: the basin's propeller page and the wind tunnel, with their
// data, the recordings and sounds the library publishes, any hidden file, and
// the notices of the 0.10.4 compiler distribution, which /sim does not ship,
// and any workshop file that is not redistributed (withheld-data.mjs). Nor is
// the training page: only the local trainer serves it (training/host.mjs), at
// /training/ and with the modules it imports beside it.
const unpublished = [withheldPath, path => Object.hasOwn(provenance.contactData, path) || path === 'bathymetry.js',
  /^(?:wreck-cabin-route|wreck-current|wreck-fish|piccard-flood|whale-camera|whale-effects)\.mjs$/,
  /^assets\/swimmer-hulls\.json$/, /^assets\/audio\/humpback-song-[12]\.mp3$/,
  /^training\//,
  /(^|\/)\./, path => path.startsWith('assets/onrt/') && !basinAsset.test(path), /^assets\/yru-tunnel\//,
  // Ocean's pinned checkout also carries per-model loaders. The shared FMI
  // host needs only each model's metadata and WebAssembly.
  /^fmi3\/[A-Z][^/]*\.mjs$/,
  /^assets\/hobie-hulls\.glb$/,
  /^assets\/island\/glass-breaking\.wav$/,
  /^onrt-propeller\.html$/, /^yru-tunnel\.html$/, /^(?:generated\/)?yru-[^/]+\.mjs$/, /^board\/THIRD-PARTY-NOTICES\.txt$/,
  path => replacedMusic.has(path) || librarySounds.some(sound => path === 'assets/audio/' + sound.file)];
export const published = path => !unpublished.some(rule => typeof rule === 'function' ? rule(path) : rule.test(path));

// The pinned Ocean models distribute their collision meshes as JS constants.
// Check the original bytes first and publish only their JSON values.
export async function oceanContacts(viewer) {
  const data = Object.create(null);
  for (const [name, expected] of Object.entries(provenance.contactData)) {
    const bytes = await readFile(join(viewer, name));
    if (createHash('sha256').update(bytes).digest('hex') !== expected) {
      throw Error('Ocean contact data differs from the pinned checkout in ' + name);
    }
    for (const [, field, value] of bytes.toString('utf8').matchAll(/^export const (\w+)=([^;]+);$/gm)) {
      if (Object.hasOwn(data, field)) throw Error('Duplicate Ocean contact field ' + field);
      data[field] = JSON.parse(value);
    }
  }
  if (Object.keys(data).sort().join(',') !== 'diverBind,diverSkin,pieces,pivots,sharkSegments') {
    throw Error('Unexpected Ocean contact data fields');
  }
  return JSON.stringify(data);
}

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

export const simIcon = join(packageDir, 'viewer/rumoca-tab.svg');
export const starterFiles = Object.freeze(['rumoca-tab.svg', 'starter.css', 'performance-timeline.css', 'starter.mjs', 'catalog-landing.mjs', 'empty-world.mjs', 'frame-errors.mjs', 'ground-grid.mjs', 'gui-actions.mjs', 'gui-launcher.mjs', 'gui-charts.mjs',
  'scene-camera.mjs', 'camera-system.mjs', 'presentation-system.mjs', 'generated/earth-materials.mjs',
  'browser-viewport.mjs', 'modelica-raster.mjs', 'modelica-rays.mjs', 'modelica-gltf.mjs',
  'modelica-mesh-buffers.mjs', 'surface-appearance.mjs',
  'frames.mjs', 'renderer-choice.mjs', 'training-camera.mjs', 'entity-picker.mjs', 'model-explorer.mjs', 'model-explorer.css', 'manifest.webmanifest', 'vendor/three.module.mjs', 'vendor/THREE-LICENSE']);

export async function starterPage({coreOnly = false, actorStudio = false, sessions = false, speech = false, catalog = false} = {}) {
  const html = await readFile(join(packageDir, 'starter.html'), 'utf8');
  const attributes = coreOnly ? ' data-core-only' : (actorStudio ? ' data-actor-studio' : '') +
    (sessions ? ' data-sessions' : '') + (catalog ? ' data-catalog' : '') + (speech ? ' data-speech' : '');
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
  + '<script src="island-landscape.js"></script><script src="visuals.js"></script>';

// City's page: the viewer page, so the two worlds share one HUD, its menus,
// panels and startup screen, running City's module in place of the Ocean
// scene's. The HUD's markup has one home, the viewer page, until it becomes a
// module of its own.
export async function cityPage(viewer, world = 'city') {
  const [pack, kind, folder] = hosts[world].model.split('.');
  const title = modelMetadata(join(packageDir, '../../modelica/packs', pack, kind, folder)).name;
  let page = await readFile(join(viewer, 'index.html'), 'utf8');
  page = replaceOnce(page, '<title>Rumoca Lab</title>', '<title>' + title + ' · Rumoca Lab</title>', 'title');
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
export const versioned = path => /^[^/]+\.(html|m?js)$/.test(path) || /^(board|worlds|generated)\/.+\.(html|m?js)$/.test(path)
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
    : text.replace(/(['"])(\.{1,2}\/[^'"\s?]+\.m?js)(?:\?[^'"\s]*)?\1/g, '$1$2?v=' + version + '$1')
      .replace(/(['"])(\.{1,2}\/[^'"\s?]+\.json)(?:\?[^'"\s]*)?\1(?=\s*with\b)/g, '$1$2?v=' + version + '$1');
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
export function withSiteWorker(path, page) {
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

// The scenes the standalone viewer still loads at flat addresses, as [address,
// file]. The generator exports them into the Standard Pack. With prebuilt views
// they were unpacked beside the other generated files and nothing is exported
// here: where CI starts the development server there is no generator and no
// Blender.
export function flatScenes(prebuiltViews = false) {
  if (!prebuiltViews) generateViews(undefined, {meshesOnly:true});
  return [['SeaRaySundancer320', 'sundancer-320.glb'], ['Rdd2', 'rdd2.glb']].map(([entity, file]) => ['assets/' + file,
    join(packageDir, '../../modelica/packs/RumPakStd/Entities', entity, 'Resources/Visualization', file)]);
}

export async function addSceneResources(add, prebuilt) {
  const scene = buildScene(prebuilt);
  for (const name of ['rumoca_scene.js','rumoca_scene_bg.wasm']) {
    const file=join(scene,name);
    if (!(await stat(file)).isFile()) throw Error('Missing Lab scene binding ' + name);
    add('assets/modelica-render/' + name,{source:'sim',file});
  }
  const kernels = join(packageDir, 'generated/shaders');
  for (const name of await readdir(kernels)) {
    if (name.endsWith('.wgsl')) add('assets/modelica-render/' + name, {source: 'sim', file: join(kernels, name)});
  }
}

// The sky's files in `entries`, the site's files by path. The planetary kernel
// is larger than a host of the site allows one file to be, so it is published
// in parts that its record lists (split-files.mjs).
export async function addAstronomy(entries, add) {
  const astronomy = join(packageDir, '../../modelica/packs/RumPakStd/Resources/Astronomy');
  for (const name of astronomyFiles) {
    add('assets/astronomy/' + name, {source:'sim', file:join(astronomy, name)});
  }
  await splitRecorded(entries, 'assets/astronomy/' + kernelRecord);
}

async function addPlayer(entries, add, {bevyHud, planetShaders, speech, sessions, sessionPlayer, scene}) {
  add('moving-company.json', {source: 'sim', text: async () => JSON.stringify(await movingCompany())});
  add('favicon.svg', {source: 'sim', file: simIcon});
  await addAstronomy(entries, add);
  await addSceneResources(add, scene);
  if (bevyHud) {
    for (const name of ['bevy_scene.js', 'bevy_scene_bg.wasm', 'bevy_hud.js', 'bevy_hud_bg.wasm']) {
      const file = resolve(bevyHud, name);
      if (!(await stat(file)).isFile()) throw new Error('Expected the Bevy viewer asset ' + file);
      add('assets/bevy-hud/' + name, {source: 'sim', file});
    }
  }
  if (planetShaders) {
    for (const name of ['weather.wasm', 'deck.wasm']) {
      const file = resolve(planetShaders, name);
      if ((await stat(file).catch(() => null))?.isFile()) add('assets/modelica-render/' + name, {source:'sim',file});
    }
  }
  add('spawn-pack.json', {source: 'sim', file: join(packageDir, '../../modelica/packs/RumPakStd/spawn-pack.json')});
  await addSessions(add, sessions, sessionPlayer);
  await addSpeech(add, speech);
}

async function addPacks(entries, add, actorStudio, packs) {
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
  return staged;
}

async function catalogSite({speech, sessions, sessionPlayer, planetShaders, actorStudio, bevyHud, scene, packs}) {
  const entries = new Map();
  const add = (path, entry) => entries.set(path, entry);
  const viewer = join(packageDir, 'viewer');
  for (const path of await sessionFiles(viewer)) add(path, {source:'sim',file:join(viewer,path)});
  await addPlayer(entries, add, {bevyHud, planetShaders, speech, sessions, sessionPlayer, scene});
  const staged = await addPacks(entries, add, actorStudio, packs);
  const pages = ['index.html',...Object.values(hosts).map(host=>host.page.slice(2)).filter(path=>!path.includes('/'))];
  for (const path of pages) {
    add(path, {source:'sim',text:()=>starterPage({actorStudio, speech, sessions, catalog:true})});
  }
  add(stagedPacks, {source:'sim',text:()=>JSON.stringify(staged.sort())});
  add('launcher.json', {source:'sim',text:()=>JSON.stringify({catalog:true,sessions:true,actorStudio:!!actorStudio})});
  return finishSite(entries, false);
}

export async function describeSite({ocean, generated, runtime, microduck, actorStudio, speech, sessions, sessionPlayer, planetShaders, bevyHud, scene, packs = [], gzipped = false, prebuiltViews = false}) {
  if (!ocean && sessions) {
    return catalogSite({speech, sessions, sessionPlayer, planetShaders, actorStudio, bevyHud, scene, packs});
  }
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

  // The standalone viewer still uses flat model URLs.
  for (const [path, file] of flatScenes(prebuiltViews)) add(path, {source: 'sim', file});

  const contacts = await oceanContacts(viewer);
  add('ocean-contacts.json', {source: 'ocean-web', text: () => contacts});
  await splitLocators(entries);

  // This package's viewer, its own files and those it took from Ocean Web
  // (viewer-provenance.json), replaces the checkout's file of the same path.
  for (const path of await filesUnder(shell)) add(path, {source: 'sim', file: join(shell, path)});
  await addPlayer(entries, add, {bevyHud, planetShaders, speech, sessions, sessionPlayer, scene});
  add('index.html', {source: 'sim', text: () => starterPage({actorStudio, speech, sessions})});
  const simulationPage = async world => {
    let page = world === 'ocean' ? await oceanPage(shell) : await cityPage(shell, world);
    if (speech) page = page.replace('<body ', '<body data-speech ');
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
  const staged = await addPacks(entries, add, actorStudio, packs);
  add('launcher.json', {source:'sim', text:()=>JSON.stringify({
    sessions:!!sessions, actorStudio:!!actorStudio, emptyDrive:entries.has('runtime/empty/manifest.json'),
    purdue:entries.has('runtime/purdue-airport/manifest.json'), indianapolis:hasCities,
  })});
  add(stagedPacks, {source: 'sim', text: () => JSON.stringify(staged.sort())});

  return finishSite(entries, gzipped, viewer);
}

async function finishSite(entries, gzipped, viewer) {
  // The version is a digest of everything published: the bytes of this
  // package's and the checkout's files, and the pinned archive's digest with
  // the names and sizes of the generated files. Not every generated file
  // carries a digest in its name, so a newly pinned archive changes the
  // version even when its files keep their names and sizes.
  const digest = createHash('sha256').update(viewer ? generatedArchive.sha256 : 'sessions').update('\0');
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
    pinnedAudio: viewer && (file => join(viewer, 'assets/audio', file)),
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
