import {execFileSync} from 'node:child_process';
import {readdir, readFile, stat} from 'node:fs/promises';
import {join, resolve, sep} from 'node:path';
import {fileURLToPath} from 'node:url';

// What /sim is made of. The development server answers requests from this
// description and the static build writes it out as files, so the two cannot
// differ. Every path is relative to /sim/.

const packageDir = fileURLToPath(new URL('.', import.meta.url));
export const pinnedOcean = 'abbde1a61cb44de3579c8c23f4d504054557f307';

// The folders Ocean Web's build generates: one runtime per system, plain and
// for races, and the shared services. They are not in its checkout.
export const generatedRoots = Object.freeze([
  'world', 'sailing', 'sloop', 'submarine', 'flight', 'motorboat', 'whaler', 'habitat', 'microduck',
  'race-world', 'race-sailing', 'race-sloop', 'race-submarine', 'race-flight', 'race-motorboat',
  'race-whaler', 'race-habitat', 'electrode', 'network-config.json',
]);

// The radio's recordings that the library publishes too. The radio plays the
// library's copy (viewer/music-radio.mjs), so /sim does not publish its own.
export const libraryMusic = Object.freeze(['tiki-bar-mixer.mp3', 'moonlight-beach.mp3', 'thief-in-the-night.mp3', 'maccary-bay.mp3',
  'mandeville.mp3', 'secret-of-tiki-island.mp3', 'vibing-over-venus.mp3', 'wholesome.mp3']);

// Not published: the model basin and the wind tunnel, which /sim does not
// offer (their data is the largest part of Ocean Web's assets), the
// recordings the library publishes, and any hidden file.
const unpublished = [/(^|\/)\./, /^assets\/onrt\//, /^assets\/yru-tunnel\//, /^onrt(-propeller)?\.html$/, /^yru-tunnel\.html$/,
  path => libraryMusic.some(track => path === 'assets/audio/' + track)];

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

async function filesUnder(root, prefix = '') {
  const entries = await readdir(join(root, prefix), {recursive: true, withFileTypes: true});
  return entries.filter(entry => entry.isFile())
    .map(entry => join(entry.parentPath, entry.name).slice(root.length + 1).split(sep).join('/'));
}

// Describes /sim from this package, the pinned Ocean Web checkout and,
// when given, a folder holding Ocean Web's generated folders.
export async function describeSite({ocean, generated}) {
  const checkout = resolve(ocean), viewer = join(checkout, 'viewer');
  const revision = execFileSync('git', ['-C', checkout, 'rev-parse', 'HEAD'], {encoding: 'utf8'}).trim();
  if (revision !== pinnedOcean) throw new Error('Check out Ocean Web ' + pinnedOcean + '.');
  const shell = join(packageDir, 'viewer');
  const entries = new Map();
  const add = (path, entry) => {
    if (!unpublished.some(rule => typeof rule === 'function' ? rule(path) : rule.test(path))) entries.set(path, entry);
  };

  // Ocean Web publishes the files its list names, one module its packaging
  // step writes beside them, and two folders whole.
  const listed = [...(await readFile(join(checkout, 'xtask/src/pages-files.txt'), 'utf8')).split('\n').filter(Boolean), 'fish-collision-shapes.mjs'];
  for (const path of [...listed, ...await filesUnder(viewer, 'assets'), ...await filesUnder(viewer, 'licenses')]) {
    add(path, branded(path) ? {source: 'ocean-web', text: async () => rumocaBrand(await readFile(join(viewer, path), 'utf8'))}
      : {source: 'ocean-web', file: join(viewer, path)});
  }
  // The checkout's link to its licence, from where the notices are published.
  add('board/UPSTREAM-NOTICES.md', {source: 'ocean-web', text: async () =>
    replaceOnce(await readFile(join(viewer, 'board/UPSTREAM-NOTICES.md'), 'utf8'), '](../../LICENSE)', '](../LICENSE-ocean_web)', 'licence link')});
  add('index.html', {source: 'ocean-web', text: () => entryPage(viewer)});
  add('LICENSE-ocean_web', {source: 'ocean-web', file: join(checkout, 'LICENSE')});
  add('NOTICE-ocean_web', {source: 'ocean-web', text: async () => (await readFile(join(checkout, 'NOTICE'), 'utf8')).replaceAll('viewer/', '')});

  // A file in this package replaces the checkout's file of the same path.
  for (const path of await filesUnder(shell)) add(path, {source: 'sim', file: join(shell, path)});

  if (generated) {
    const folder = resolve(generated);
    for (const root of generatedRoots) {
      const info = await stat(join(folder, root)).catch(() => null);
      if (!info) throw new Error('The generated folder has no ' + root + '.');
      for (const path of info.isFile() ? [root] : await filesUnder(folder, root)) add(path, {source: 'ocean-web-pages', file: join(folder, path)});
    }
  }

  return {
    hasGenerated: Boolean(generated),
    // The checkout's copy of a recording the library is relied on for.
    pinnedMusic: track => join(viewer, 'assets/audio', track),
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
