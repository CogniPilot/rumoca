import {generateViews,runCodegen} from '../lab/build-weather-runtime.mjs';
import {geographicWorld} from '../lab/viewer/catalog-worlds.mjs';
import { execFileSync } from 'node:child_process';
import { cpSync, copyFileSync, existsSync, mkdirSync, readFileSync, readdirSync, writeFileSync } from 'node:fs';
import { constants, gzipSync } from 'node:zlib';
import { dirname, join, relative, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { buildPreviewReference, buildReference, referenceEntries } from './reference-build.mjs';
import { visualFiles, checkVisuals, modelPackages, modelMetadata, drivingMetadata, placementModel, placementPoints, scenarioAdapters, checkedSystems } from '../../infra/modelica_models/model-metadata.mjs';

const here = fileURLToPath(new URL('.', import.meta.url));
const repo = resolve(here, '../..');
// node build.mjs [out] [--catalog-only] [--main-ref <ref>] [--codegen <file>]:
// --main-ref names the commit the reference lists as `main` (default HEAD),
// --codegen the built rumoca-lab-codegen program (default: the one on PATH).
const [outArg, ...flags] = process.argv.slice(2);
const out = resolve(outArg || join(repo, 'target/model-browser'));
const training = flags.includes('--training');
const catalogOnly = training || flags.includes('--catalog-only');
const codegenAt = flags.indexOf('--codegen');
const codegen = codegenAt < 0 ? undefined : flags[codegenAt + 1];
if (codegenAt >= 0 && (!codegen || codegen.startsWith('--'))) throw Error('--codegen needs a program file');
if (training) runCodegen(['--training-catalog'], undefined, codegen);
else {
  generateViews(undefined, {codegen});
  generateViews(undefined, {meshesOnly:true, codegen});
}
const {discoverable} = await import('../lab/viewer/gui-launcher.mjs');
const catalog = join(here,'../lab/viewer/generated/training-tasks.json');
const entities = training && new Set(JSON.parse(readFileSync(catalog,'utf8')).map(t=>t.model));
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
// Preserve the source paths so different assets can each supply a LICENSE.
function assetNotes(root, destination, base) {
  const notes = [];
  function visit(dir) {
    for (const file of readdirSync(dir,{withFileTypes:true})) {
      const path = join(dir,file.name);
      if (file.isDirectory()) {
        if (file.name !== 'Reference') visit(path);
      } else if (file.isFile() && /^(?:readme|notices?|licenses?|attribution|credits)(?:[.-].+)?$/i.test(file.name)) {
        const name = relative(root,path).replaceAll('\\','/');
        const copy = join('notices',name);
        mkdirSync(dirname(join(destination,copy)),{recursive:true});
        copyFileSync(path,join(destination,copy));
        notes.push({name,url:base+'notices/'+name});
      }
    }
  }
  visit(root);
  return notes.sort((a,b)=>a.name.localeCompare(b.name,'en'));
}

function add(pack, kind, dir, parts, entry, metadata) {
  if (training && !entities.has([pack,kind,...parts,entry].join('.'))) return;
  if (training) {
    // The trainer supplies its own rig. Publish only the model card and source here.
    metadata = {name:metadata.name, tags:metadata.tags, notice:metadata.notice};
  } else metadata = drivingMetadata(join(here, '../lab/viewer/generated'), metadata);
  const listed = discoverable({kind, tags:metadata.tags, libraryOnly:!parts.length});
  const folder = parts.at(-1) ?? entry;
  const source = join(dir, entry + '.mo');
  const body = readFileSync(source, 'utf8');
  const description = (kind === 'Entities' && parts.length ? readFileSync(join(dir, 'package.mo'), 'utf8') : body)
    .match(/(?:package|model|block)\s+\w+\s+"([^"]+)"/)?.[1] || title(folder);
  const names = [kind, ...parts, entry];
  const id = (pack === 'RumPakStd' ? names : [pack, ...names]).join('.');
  const qualified = [pack, ...names];
  const vis = join(dir, 'Resources/Visualization', parts.length ? '' : entry);
  // An unlisted entity can still supply meshes to another model's render slots.
  const assets = visualFiles(vis,metadata).filter(file =>
    training ? /^preview\.(png|webp|jpg|svg)$/.test(file) : listed || file.endsWith('.glb'));
  if (!listed && !assets.length) return;
  if (kind === 'Worlds' && assets.includes('manifest.json')) {
    const {scene,tiles,layers} = modelMetadata(vis,'manifest.json');
    if (scene || tiles || layers) metadata = {...metadata,preview:{scene,tiles,layers,...metadata.preview}};
  }
  if (!training && listed && parts.length) checkVisuals(folder, metadata, assets, kind === 'Entities');
  const audioFolder = join(dir, 'Resources/Audio');
  const audio = !training && parts.length && existsSync(audioFolder) ? readdirSync(audioFolder, {withFileTypes: true})
    .filter(file => file.isFile()).map(file => file.name) : [];
  const destination = join(out, 'models', id);
  mkdirSync(destination, {recursive: true});
  const name = metadata.name ?? title(folder);
  if (listed) writeFileSync(join(destination, 'model.json'), JSON.stringify({...metadata, name}));
  // A 3D model is published only gzip-compressed, as x.glb.gz: /sim unpacks it
  // where it loads a library model (packages/lab/viewer/library-model.mjs), and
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
  if (!listed) return;
  if (audio.length) {
    mkdirSync(join(destination, 'audio'), {recursive: true});
    for (const file of audio) copyFileSync(join(audioFolder, file), join(destination, 'audio', file));
  }
  copyFileSync(source, join(destination, entry + '.mo'));
  const base = 'models/' + id + '/';
  const thumbnail = assets.find(a => /^preview\.(png|webp|jpg|svg)$/.test(a));
  if (!thumbnail && (pack==='RumPakStd' || pack==='RumPakCities')) throw Error('Missing thumbnail for '+id);
  const repository = 'https://github.com/CogniPilot/rumoca/tree/' + revision + '/' + relative(repo, parts.length ? dir : source).replaceAll('\\','/');
  const components = kind === 'Worlds' ? readdirSync(dir,{withFileTypes:true}).flatMap(f => {
    if (f.isDirectory() && existsSync(join(dir,f.name,'package.mo'))) return [
      {name:modelMetadata(join(dir,f.name)).name ?? title(f.name),url:repository+'/'+f.name}];
    if (f.isFile() && f.name.endsWith('.mo') && !['package.mo','World.mo'].includes(f.name)) return [{name:title(f.name.slice(0,-3)),url:repository+'/'+f.name}];
    return [];
  }) : [];
  const notices = parts.length ? assetNotes(dir,destination,base) : [];
  const credits = notices.find(note=>note.name==='Resources/README.md')?.url;
  const variants = kind === 'Entities' && parts.length ? scenarioAdapters(dir).map(name => ({
    name, model:qualified.slice(0,-1).concat(name).join('.'), url:repository+'/'+name+'.mo'
  })) : [];
  const environment = kind === 'Worlds' ? placementModel(qualified.join('.'), metadata) : undefined;
  const internal = new Set([metadata.matchAsset, ...(metadata.matchAudio ?? []).map(effect=>effect.clip)]);
  items.push({id, key: folder, variants, kind, tags: metadata.tags ?? [], name, description,
    replaces: metadata.replaces,
    spawnPoints: placementPoints(dir,metadata), preview: metadata.preview, scenarios: metadata.scenarios,
    environment, systems: environment && checkedSystems(sceneIndex,environment),
    notice: metadata.notice, traffic: metadata.traffic,
    cameras: metadata.cameras, visualization: metadata.visualization,
    model: qualified.join('.'), source: base + entry + '.mo', thumbnail: thumbnail && base + thumbnail,
    repository, components, credits, notices,
    libraryOnly:kind==='Entities' && !parts.length || undefined,
    resources: [...assets.filter(a => a !== thumbnail), ...audio.map(file => "audio/" + file)]
      .filter(file => !internal.has(file)).map(file => ({name: file, url: base + file}))});
}

// Keep library documentation out of the placement and downloadable asset manifests.
function buildCoreCatalog(entries) {
  const history = JSON.parse(readFileSync(join(repo,'modelica/packs/component-interfaces.json'),'utf8'));
  const rows = [];
  function addClass(entry, kind, key, details) {
    const {id,description,path,parent,line} = entry;
    rows.push({id,model:id,kind,key,name:title(key),description,tags:[parent.split('.').at(-1)],
      repository:'https://github.com/CogniPilot/rumoca/blob/'+revision+'/'+path+'#L'+line,
      components:[],resources:[],variants:[],...details});
  }
  for (const [id,versions] of Object.entries(history)) {
    const port = entries.get(id);
    const slot = entries.get(id.replace(/Port$/, 'Slot'));
    if (port?.kind!=='Connector' || slot?.kind!=='Connector') throw Error('Missing component pair for '+id);
    const key = id.split('.').at(-1).slice(0,-4) || port.parent.split('.').at(-1);
    const [version,schema] = Object.entries(versions).at(-1);
    const fields = Object.entries(schema).map(([name,type])=>{
      const split = name.lastIndexOf('.');
      const owner = split<0 ? port : entries.get(schema[name.slice(0,split)].split(' ').at(-1));
      const field = owner?.members.find(member=>member.name===name.slice(split+1));
      return {name,type,description:field?.description};
    });
    addClass(port,'Components',key,{slot:slot.id,version,fields});
  }
  for (const entry of entries.values()) {
    if (entry.parent==='Rumoca.Simulation.Systems' && entry.kind==='Model' && !entry.partial)
      addClass(entry,'Systems',entry.id.split('.').at(-1));
  }
  writeFileSync(join(out,'documentation','catalog.json'),JSON.stringify(rows));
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
  const devices = join(root,'Entities');
  if (existsSync(devices)) {
    for (const json of readdirSync(devices).filter(file=>file.endsWith('.json'))) {
      const name = json.slice(0,-5);
      if (existsSync(join(devices,name+'.mo'))) add(pack,'Entities',devices,[],name,modelMetadata(devices,json));
    }
  }
  const systems = join(root,'Systems');
  if (!existsSync(systems)) continue;
  for (const file of readdirSync(systems).filter(file => file.endsWith('.mo') && file !== 'package.mo')) {
    const name = file.slice(0,-3);
    add(pack,'Systems',systems,[],name,modelMetadata(systems,name+'.json'));
  }
}
if (training) {
  const listed = new Set(items.map(i=>i.model));
  for (const name of entities) if (!listed.has(name)) throw Error('No library entity matches the training task for '+name);
}
mkdirSync(out, {recursive:true});
items.sort((a,b) => a.name.localeCompare(b.name, 'en'));
for (const f of ['index.html','catalog.mjs','training.mjs','configure.mjs','geographic.mjs','earth-globe.mjs','gui-browser.mjs','browser-theme.mjs','library-shell.mjs','style.css','audio.html','audio.mjs']) copyFileSync(join(here,f),join(out,f));
copyFileSync(catalog,join(out,'training-tasks.json'));
if (training) {
  const index = join(out,'index.html');
  writeFileSync(index,readFileSync(index,'utf8').replace('<body>', '<body data-training-catalog>'));
}
cpSync(join(here,'earth-globe'),join(out,'earth-globe'),{recursive:true});
for (const file of ['gui-launcher.mjs','catalog-worlds.mjs'])
  copyFileSync(join(here,'../lab/viewer',file),join(out,file));
if (!training) cpSync(join(standard,'Resources/Audio'),join(out,'audio'),{recursive:true});
copyFileSync(join(repo,'packages/lab/viewer/rumoca-tab.svg'),join(out,'rumoca.svg'));
for (const file of ['LICENSE', 'NOTICE']) copyFileSync(join(repo,file), join(out,file+'.txt'));
// The download is the release's archive, which the release job attaches to the
// release (ci.yml). The site holds no copy of it. The workspace version is the
// latest release's: the release change sets it on the commit that is tagged.
const version = readFileSync(join(repo,'Cargo.toml'),'utf8').match(/^\[workspace\.package\]\n(?:[^\[\n].*\n)*?version = "([\w.-]+)"/m)?.[1];
if (!version) throw Error('The workspace states no version');
writeFileSync(join(out,'release.json'),JSON.stringify({version,
  archive:'https://github.com/CogniPilot/rumoca/releases/download/v'+version+'/rumoca-library-'+version+'.zip',
  standardArchive:'https://github.com/CogniPilot/rumoca/releases/download/v'+version+'/rumoca-standard-'+version+'.zip'}));
// Keep the resources available to the terrain host, which installs its
// own geographic entry once its scene builder and sessions are ready.
const standalone = items.filter(item => !geographicWorld(item));
writeFileSync(join(out,'catalog.json'),JSON.stringify(standalone));
console.log('Built '+standalone.length+' catalog entries in '+out);
if (catalogOnly) {
  buildPreviewReference({repo, out, browserSource:here});
} else {
  buildReference({repo, out, browserSource:here, mainRef});
}
buildCoreCatalog(referenceEntries(repo));
