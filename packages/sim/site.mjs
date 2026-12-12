import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readdir, readFile, stat} from 'node:fs/promises';
import {join, resolve, sep} from 'node:path';
import {fileURLToPath} from 'node:url';
import {checkoutCommit, librarySourceDigest, requireBuiltFrom} from './runtime-provenance.mjs';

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

// A sound the library publishes too, which a module of the pinned viewer loads
// by its own address. /sim does not publish its copy: the module is published
// with the library's address in place of that one.
export const librarySounds = Object.freeze([
  {file: 'dark-rainy-night.mp3', library: 'audio/Effects/dark-rainy-night.mp3', module: 'regatta.mjs',
    address: "new URL('./assets/audio/dark-rainy-night.mp3',import.meta.url)"},
]);

// The Hobie 16's rigging as James picked it (Dec 7, "Both"): its jib sheets
// were a braid of mostly cream on a white base and read as white flashes at
// a distance, and the stainless traveler fittings beside the mainsheet were
// glossy enough to flip from dark to white between frames. The jib sheets are
// solid red rope with a darker tracer, and the deck hardware's metal is rougher.
export const hobieJibSheetRed = 0xb5372c;
const hobieJibSheetHex = '0x' + hobieJibSheetRed.toString(16);
export const hobieRigging = Object.freeze([
  {what: 'the jib sheet colour', from: 'const sheetColor=0xd6c388;', to: 'const sheetColor=' + hobieJibSheetHex + ';'},
  {what: 'the jib sheet tracer', from: "color===mainSheetColor?'#4f4c52':", to: "color===mainSheetColor?'#4f4c52':color===" + hobieJibSheetHex + "?'#6a1a14':"},
  {what: 'the deck hardware metal roughness', from: 'roughness:metal>.5?.31:.63', to: 'roughness:metal>.5?.58:.63'},
]);

// Not published: the basin's propeller page and the wind tunnel, with their
// data, the recordings and sounds the library publishes, and any hidden file.
const unpublished = [/(^|\/)\./, path => path.startsWith('assets/onrt/') && !basinAsset.test(path), /^assets\/yru-tunnel\//,
  /^onrt-propeller\.html$/, /^yru-tunnel\.html$/,
  path => [...libraryMusic, ...librarySounds.map(sound => sound.file)].some(file => path === 'assets/audio/' + file)];
const published = path => !unpublished.some(rule => typeof rule === 'function' ? rule(path) : rule.test(path));

// A published page's link to a page that is not published. The page is
// published without it, so /sim offers nothing it cannot open.
const withheldLinks = Object.freeze({
  'onrt.html': {to: 'onrt-propeller.html', link: '<a class="flow-link" href="./onrt-propeller.html">Explore 3D propeller flow <span aria-hidden="true">→</span></a>\n'},
});

function rumocaBrand(content) {
  return content.replaceAll(/Ocean Web/gi, 'Rumoca Sim')
    .replaceAll(/ocean_web · ocean robotics/gi, 'Rumoca Sim')
    .replaceAll('Back to ocean_web', 'Back to Rumoca Sim');
}
// Pinned text files whose wording names the application.
const branded = file => file.endsWith('.html') || file === 'sailing-live.mjs' || file === 'wreck-volume.mjs';

function replaceOnce(text, from, to, what) {
  if (text.split(from).length !== 2) throw new Error('Ocean viewer markup changed: ' + what);
  return text.replace(from, () => to);
}

// The entry page: Ocean Web's page with this package's setup controls.
async function entryPage(viewer) {
  const controls = await readFile(join(packageDir, 'scenario-controls.html'), 'utf8');
  let page = rumocaBrand(await readFile(join(viewer, 'index.html'), 'utf8'));
  page = replaceOnce(page, '<body>', '<body data-default-runtime="world">', 'body');
  page = replaceOnce(page, '</details></div>\n<div class="entry-actions">', '</details>' + controls + '</div>\n<div class="entry-actions">', 'entry controls');
  page = replaceOnce(page, '</head>', '<link rel="stylesheet" href="./setup.css"><link rel="manifest" href="./manifest.webmanifest"></head>', 'head');
  page = replaceOnce(page, '<script type="module" src="sailing-live.mjs', '<script type="module" src="./setup.mjs"></script><script type="module" src="sailing-live.mjs', 'entry module');
  return replaceOnce(page, 'name="ocean-electrode-url" content=""', 'name="ocean-electrode-url" content="./electrode/"', 'electrode address');
}

// The pages and modules that carry the site's version in every address they
// load a module or stylesheet from: the pages and modules beside the entry
// page, the board's, every world's, the two FMI loader modules, and each generated runtime's
// worker, which imports modules of the page. A browser then never mixes
// modules of two deployments, however long it caches a file.
const runtimeWorker = path => /^[^/]+\/ocean-world-worker\.mjs$/.test(path);
const versioned = path => /^[^/]+\.(html|m?js)$/.test(path) || /^(board|worlds)\/.+\.(html|m?js)$/.test(path)
  || path === 'fmi3/instance.mjs' || path === 'fmi3/co-simulation.mjs' || runtimeWorker(path);

function withVersion(path, text, version) {
  // A runtime's worker: only the page's modules it imports. The files beside it are named by their digests
  // or loaded by its own unversioned siblings, and a module must have one address.
  if (runtimeWorker(path)) return text.replace(/(['"])(\.\.\/[^'"\s?]+\.m?js)(?:\?[^'"\s]*)?\1/g, '$1$2?v=' + version + '$1');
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
// Rumoca.Worlds.Ocean.MicroDuckRollerSystem, takes the place of the pinned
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
export async function describeSite({ocean, generated, runtime, microduck, gzipped = false}) {
  const checkout = resolve(ocean), viewer = join(checkout, 'viewer');
  const revision = execFileSync('git', ['-C', checkout, 'rev-parse', 'HEAD'], {encoding: 'utf8'}).trim();
  if (revision !== pinnedOcean) throw new Error('Check out Ocean Web ' + pinnedOcean + '.');
  const shell = join(packageDir, 'viewer');
  // The viewer code taken from Ocean Web into this package (viewer-provenance.json):
  // read from here, not from the checkout.
  const imported = new Set(Object.keys(JSON.parse(await readFile(join(packageDir, 'viewer-provenance.json'), 'utf8')).files));
  const from = path => join(imported.has(path) ? shell : viewer, path);
  const source = path => imported.has(path) ? 'sim' : 'ocean-web';
  const entries = new Map();
  const add = (path, entry) => {
    if (published(path)) entries.set(path, entry);
  };

  // Ocean Web publishes the files its list names, one module its packaging
  // step writes beside them, and two folders whole.
  const listed = [...(await readFile(join(checkout, 'xtask/src/pages-files.txt'), 'utf8')).split('\n').filter(Boolean), 'fish-collision-shapes.mjs'];
  for (const path of [...listed, ...await filesUnder(viewer, 'assets'), ...await filesUnder(viewer, 'licenses')]) {
    add(path, branded(path) ? {source: source(path), text: async () => rumocaBrand(await readFile(from(path), 'utf8'))}
      : {source: source(path), file: from(path)});
  }
  // A file of the pinned viewer that is published with one piece of its text replaced.
  const edited = (path, why, edit) => {
    const pinned = entries.get(path);
    if (!pinned) throw new Error(path + ' is not published, so it cannot be published ' + why + '.');
    entries.set(path, {source: pinned.source, text: async () => edit((await contentOf(pinned)).toString('utf8'))});
  };
  for (const [path, {to, link}] of Object.entries(withheldLinks)) {
    if (published(to)) throw new Error(path + ' would lose its link to ' + to + ', which is published.');
    edited(path, 'without its link to ' + to, text => replaceOnce(text, link, '', 'link to ' + to));
  }
  for (const {file, library, module, address} of librarySounds) {
    edited(module, "with the library's address of " + file, text =>
      replaceOnce(text, address, address.replace('./assets/audio/' + file, '../library/' + library), 'address of ' + file));
  }
  edited('board/boat.mjs', 'with the Hobie 16 rigging James picked', text =>
    hobieRigging.reduce((edited, {what, from, to}) => replaceOnce(edited, from, to, what), text));
  // The checkout's link to its licence, from where the notices are published.
  add('board/UPSTREAM-NOTICES.md', {source: 'sim', text: async () =>
    replaceOnce(await readFile(from('board/UPSTREAM-NOTICES.md'), 'utf8'), '](../../LICENSE)', '](../LICENSE-ocean_web)', 'licence link')});
  add('index.html', {source: 'sim', text: () => entryPage(shell)});
  add('LICENSE-ocean_web', {source: 'ocean-web', file: join(checkout, 'LICENSE')});
  add('NOTICE-ocean_web', {source: 'ocean-web', text: async () => (await readFile(join(checkout, 'NOTICE'), 'utf8')).replaceAll('viewer/', '')});

  // A file of this package's own replaces the checkout's file of the same path.
  for (const path of await filesUnder(shell)) if (!imported.has(path)) add(path, {source: 'sim', file: join(shell, path)});

  const folder = resolve(generated);
  for (const root of generatedRoots) {
    const info = await stat(join(folder, root)).catch(() => null);
    if (!info) throw new Error('The generated folder has no ' + root + '.');
    for (const path of info.isFile() ? [root] : await filesUnder(folder, root)) add(path, {source: 'ocean-web-pages', file: join(folder, path)});
  }

  const repository = join(packageDir, '..', '..');
  const built = {rumocaCommit: checkoutCommit(repository), librarySha256: await librarySourceDigest(join(repository, 'modelica'))};
  const libraryRuntime = async (folder, published) => {
    const manifest = JSON.parse(await readFile(join(resolve(folder), 'manifest.json'), 'utf8'));
    requireBuiltFrom(manifest, built, 'The runtime in ' + folder);
    for (const path of await filesUnder(resolve(folder))) add(published + path, {source: 'runtime', file: join(resolve(folder), path)});
  };
  await libraryRuntime(runtime, 'runtime/');
  for (const path of [...entries.keys()]) if (path.startsWith(libraryMicroduckRollers)) entries.delete(path);
  await libraryRuntime(microduck, libraryMicroduckRollers);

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
    if (!path.endsWith('.html') || ownWorker(path)) continue;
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
  return entry.file ? readFile(entry.file) : Buffer.from(await entry.text(), 'utf8');
}
