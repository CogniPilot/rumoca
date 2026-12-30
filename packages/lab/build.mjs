import {generateViews} from './build-weather-runtime.mjs';
import {copyFile, mkdir, readFile, rm, stat, writeFile} from 'node:fs/promises';
import {dirname, join, resolve} from 'node:path';
import {fileURLToPath} from 'node:url';
import {parseArgs} from 'node:util';
import {prepareBrowser} from './session-pack.mjs';
import {viewerModules} from './session-files.mjs';
import {addSceneResources, contentOf, describeSite, libraryMusic, librarySounds, simIcon, stagedPack, starterFiles, starterPage} from './site.mjs';

// Writes /sim as plain files into a folder that is published as a static
// site. site-size.mjs measures the finished folder against the host's limit.
const {positionals: [sitePath], values} = parseArgs({
  allowPositionals: true,
  options: {ocean: {type: 'string'}, generated: {type: 'string'}, runtime: {type: 'string'}, microduck: {type: 'string'},
    speech: {type: 'string'}, sessions: {type: 'string'}, 'session-player': {type: 'string'}, precompile: {type:'string'},
    'bevy-hud': {type: 'string'},
    'planet-shaders': {type: 'string'},
    scene: {type: 'string'},
    pack: {type: 'string', multiple: true, default: []}, 'actor-studio': {type: 'string'}, 'core-only': {type: 'boolean'}},
});
generateViews();
if (sitePath && values['core-only']) {
  const sim = join(resolve(sitePath), 'sim');
  const viewer = fileURLToPath(new URL('./viewer/', import.meta.url));
  await mkdir(sim, {recursive: true});
  await copyFile(simIcon, join(sim, 'favicon.svg'));
  const resources = new Map();
  await addSceneResources((name, asset) => resources.set(name, asset.file), values.scene);
  for (const file of await viewerModules(viewer, starterFiles, true)) {
    resources.set(file, join(viewer, file));
  }
  for (const [file, source] of resources) {
    const destination = join(sim, file);
    await mkdir(dirname(destination), {recursive: true});
    await copyFile(source, destination);
  }
  await writeFile(join(sim, 'index.html'), await starterPage({coreOnly: true}));
  console.log('Built offline Empty World in ' + sim);
  process.exit(0);
}
const catalog = values.sessions && !values.ocean;
if (!sitePath || (!catalog && (!values.ocean || !values.generated || !values.runtime || !values.microduck))) {
  throw new Error('Usage: node packages/lab/build.mjs SITE_FOLDER --core-only, --sessions FOLDER --session-player PLAYER [--precompile REGEX] [--speech DIRECTORY] [--scene DIRECTORY], or specify --ocean, --generated, --runtime, --microduck and optional --pack WORLD=STAGED_FOLDER or --actor-studio DIRECTORY');
}
if (values.precompile != null) await prepareBrowser(values.sessions,values['session-player'],values.precompile);
const site = await describeSite({ocean: values.ocean, generated: values.generated, runtime: values.runtime, microduck: values.microduck,
  speech: values.speech, sessions: values.sessions, sessionPlayer: values['session-player'],
  actorStudio: values['actor-studio'], planetShaders: values['planet-shaders'], scene: values.scene, bevyHud: values['bevy-hud'], packs: values.pack.map(stagedPack), gzipped: true});
const out = join(resolve(sitePath), 'sim');

// The radio and hull loops use the library's Opus recordings. For unmodified
// effects, also require a byte match with the pinned source.
if (site.pinnedAudio) for (const file of ['index.json',...libraryMusic]) {
  const path=join(resolve(sitePath),'library/audio',file);
  if (!(await stat(path).catch(()=>null))?.isFile()) throw Error('Missing radio asset ' + path);
}
if (site.pinnedAudio) for (const {file, library, converted} of librarySounds) {
  const published = await readFile(join(resolve(sitePath), 'library', library)).catch(() => null);
  if (!published?.length) throw Error('Missing shared audio asset ' + library);
  if (!converted && !published.equals(await readFile(site.pinnedAudio(file)))) {
    throw new Error('The library beside /sim does not publish ' + file + ' as Ocean Web has it. Build the library into ' + join(sitePath, 'library') + ' first.');
  }
}
await rm(out, {recursive: true, force: true});
const bySource = {};
for (const path of site.paths()) {
  const entry = site.entry(path), target = join(out, path);
  await mkdir(dirname(target), {recursive: true});
  if (entry.file) await copyFile(entry.file, target);
  else await writeFile(target, await contentOf(entry));
  const part = bySource[entry.source] ??= {files: 0, bytes: 0};
  part.files++;
  part.bytes += (await stat(target)).size;
}

const megabytes = bytes => (bytes / 1e6).toFixed(1) + ' MB';
const total = Object.values(bySource).reduce((sum, part) => sum + part.bytes, 0);
console.log('/sim version ' + site.version + ': ' + megabytes(total) + ' in ' + site.paths().length + ' files. '
  + Object.entries(bySource).map(([source, part]) => source + ' ' + megabytes(part.bytes) + ' (' + part.files + ')').join(', ') + '.');
