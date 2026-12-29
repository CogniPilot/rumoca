import { execFileSync } from 'node:child_process';
import { cpSync, copyFileSync, existsSync, mkdirSync, readFileSync, readdirSync, writeFileSync } from 'node:fs';
import { constants, gzipSync } from 'node:zlib';
import { join, relative, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { buildReference } from './reference-build.mjs';
import { modelPackages, modelMetadata, placementModel, placementPoints, scenarioAdapters, checkedSystems } from '../../modelica/packs/model-metadata.mjs';

const here = fileURLToPath(new URL('.', import.meta.url));
const repo = resolve(here, '../..');
// node build.mjs [out] [--catalog-only] [--main-ref <ref>]: --main-ref names
// the commit the reference lists as `main` (default HEAD).
const [outArg, ...flags] = process.argv.slice(2);
const out = resolve(outArg || join(repo, 'target/model-browser'));
const catalogOnly = flags.includes('--catalog-only');
const mainRefAt = flags.indexOf('--main-ref');
const mainRef = mainRefAt < 0 ? undefined : flags[mainRefAt + 1];
if (mainRefAt >= 0 && (!mainRef || mainRef.startsWith('--'))) throw Error('--main-ref needs a Git ref');
const standard = join(repo, 'modelica/packs/RumPakStd');
const packRoots = readdirSync(join(repo,'modelica/packs'),{withFileTypes:true})
  .filter(entry => entry.isDirectory() && existsSync(join(repo,'modelica/packs',entry.name,'source-pack.json')))
  .map(entry => join(repo,'modelica/packs',entry.name));
const revision = execFileSync('git', ['rev-parse', 'HEAD'], {cwd: repo, encoding: 'utf8'}).trim();
const sceneIndex = JSON.parse(readFileSync(join(repo,'modelica/packs/scene-index.json'),'utf8'));
const items = [];
const title = id => id.replace(/([a-z])([A-Z0-9])/g, '$1 $2');
function add(pack, kind, dir, parts, entry, metadata) {
  const folder = parts.at(-1) ?? entry;
  const source = join(dir, entry + '.mo');
  const body = readFileSync(source, 'utf8');
  const description = (kind === 'Entities' ? readFileSync(join(dir, 'package.mo'), 'utf8') : body)
    .match(/(?:package|model)\s+\w+\s+"([^"]+)"/)?.[1] || title(folder);
  const names = [kind, ...parts, entry];
  const id = (pack === 'RumPakStd' ? names : [pack, ...names]).join('.');
  const qualified = [pack, ...names];
  const vis = join(dir, 'Resources/Visualization');
  const assets = existsSync(vis) ? readdirSync(vis, {withFileTypes: true}).filter(f => f.isFile()).map(f => f.name) : [];
  const preview = metadata.preview?.scene;
  if (preview?.includes('/')) {
    if (!/^[\w.-]+(?:\/[\w.-]+)*\.glb$/.test(preview) || preview.split('/').includes('..')) {
      throw Error('Invalid scene path in ' + dir);
    }
    assets.push(preview);
  }
  const audioFolder = join(dir, 'Resources/Audio');
  const audio = existsSync(audioFolder) ? readdirSync(audioFolder, {withFileTypes: true})
    .filter(file => file.isFile()).map(file => file.name) : [];
  const destination = join(out, 'models', id);
  mkdirSync(destination, {recursive: true});
  const name = metadata.name ?? title(folder);
  writeFileSync(join(destination, 'model.json'), JSON.stringify({...metadata, name}));
  // A 3D model is published only gzip-compressed, as x.glb.gz: /sim unpacks it
  // where it loads a library model (packages/sim/viewer/library-model.mjs), and
  // this page where a visitor downloads one (catalog.mjs).
  for (const asset of assets) {
    if (asset.includes('/')) {
      const subfolder = asset.split('/').slice(0,-1).join('/');
      mkdirSync(join(destination, subfolder), {recursive:true});
      for (const file of ['NOTICE.md','LICENSE.txt']) {
        const source = join(dir,'Resources',subfolder,file);
        if (existsSync(source)) copyFileSync(source,join(destination,subfolder,file));
      }
    }
    if (asset.endsWith('.glb')) {
      writeFileSync(join(destination, asset + '.gz'),
        gzipSync(readFileSync(join(vis, asset)), {level: constants.Z_BEST_COMPRESSION}));
    } else {
      copyFileSync(join(vis, asset), join(destination, asset));
    }
  }
  if (audio.length) {
    mkdirSync(join(destination, 'audio'), {recursive: true});
    for (const file of audio) copyFileSync(join(audioFolder, file), join(destination, 'audio', file));
  }
  copyFileSync(source, join(destination, entry + '.mo'));
  const base = 'models/' + id + '/';
  const thumbnail = assets.find(a => /^preview\.(png|webp|jpg)$/.test(a));
  const repository = 'https://github.com/CogniPilot/rumoca/tree/' + revision + '/' + relative(repo, parts.length ? dir : source).replaceAll('\\','/');
  const components = kind === 'Worlds' ? readdirSync(dir,{withFileTypes:true}).flatMap(f => {
    if (f.isDirectory() && existsSync(join(dir,f.name,'package.mo'))) return [
      {name:modelMetadata(join(dir,f.name)).name ?? title(f.name),url:repository+'/'+f.name}];
    if (f.isFile() && f.name.endsWith('.mo') && !['package.mo','World.mo'].includes(f.name)) return [{name:title(f.name.slice(0,-3)),url:repository+'/'+f.name}];
    return [];
  }) : [];
  const credits = existsSync(join(dir,'Resources/README.md')) ? repository+'/Resources/README.md' : undefined;
  const variants = kind === 'Entities' ? scenarioAdapters(dir).map(name => ({
    name, model:qualified.slice(0,-1).concat(name).join('.'), url:repository+'/'+name+'.mo'
  })) : [];
  const environment = kind === 'Worlds' ? placementModel(qualified.join('.'), metadata) : undefined;
  items.push({id, key: folder, variants, kind, tags: metadata.tags ?? [], name, description,
    spawnPoints: placementPoints(dir,metadata), preview: metadata.preview, scenarios: metadata.scenarios,
    environment, systems: environment && checkedSystems(sceneIndex,environment),
    cameras: metadata.cameras, visualization: metadata.visualization,
    model: qualified.join('.'), source: base + entry + '.mo', thumbnail: thumbnail && base + thumbnail,
    repository, components, credits,
    resources: [...assets.filter(a => a !== thumbnail), ...audio.map(file => "audio/" + file)]
      .map(file => ({name: file, url: base + file}))});
}

for (const root of packRoots) {
  const {package:pack} = JSON.parse(readFileSync(join(root,'source-pack.json'),'utf8'));
  for (const kind of ['Entities','Worlds']) {
    const directory = join(root,kind);
    if (!existsSync(directory)) continue;
    for (const {name,folder} of modelPackages(directory)) {
      const metadata = modelMetadata(folder);
      const entry = metadata.entry ?? (kind === 'Worlds' ? 'World' : 'Plant');
      if (existsSync(join(folder,entry+'.mo'))) add(pack,kind,folder,[name],entry,metadata);
    }
  }
  const systems = join(root,'Systems');
  if (!existsSync(systems)) continue;
  for (const file of readdirSync(systems).filter(file => file.endsWith('.mo') && file !== 'package.mo')) {
    const name = file.slice(0,-3);
    add(pack,'Systems',systems,[],name,modelMetadata(systems,name+'.json'));
  }
}
items.sort((a,b) => a.name.localeCompare(b.name, 'en'));
for (const f of ['index.html','catalog.mjs','training.mjs','style.css','audio.html','audio.mjs']) copyFileSync(join(here,f),join(out,f));
cpSync(join(standard,'Resources/Audio'),join(out,'audio'),{recursive:true});
copyFileSync(join(repo,'assets/brand/rumoca.svg'),join(out,'rumoca.svg'));
for (const file of ['LICENSE', 'NOTICE']) copyFileSync(join(repo,file), join(out,file+'.txt'));
// The download is the release's archive, which the release job attaches to the
// release (ci.yml). The site holds no copy of it. The workspace version is the
// latest release's: the release change sets it on the commit that is tagged.
const version = readFileSync(join(repo,'Cargo.toml'),'utf8').match(/^\[workspace\.package\]\n(?:[^\[\n].*\n)*?version = "([\w.-]+)"/m)?.[1];
if (!version) throw Error('The workspace states no version');
writeFileSync(join(out,'release.json'),JSON.stringify({version,
  archive:'https://github.com/CogniPilot/rumoca/releases/download/v'+version+'/rumoca-library-'+version+'.zip',
  standardArchive:'https://github.com/CogniPilot/rumoca/releases/download/v'+version+'/rumoca-standard-'+version+'.zip'}));
writeFileSync(join(out,'catalog.json'),JSON.stringify(items));
console.log('Built '+items.length+' catalog entries in '+out);
// Packaging the static catalog does not require a native compiler. The
// complete site also builds the API reference from the compiler's AST.
if (!catalogOnly) {
  buildReference({repo, out, browserSource: here, mainRef});
}
