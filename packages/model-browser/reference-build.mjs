import { execFileSync } from 'node:child_process';
import { copyFileSync, existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { constants, gzipSync } from 'node:zlib';
import {runCodegen} from '../lab/build-weather-runtime.mjs';
import {describeAst, documentGroup} from './reference-sources.mjs';
import {modelMetadata} from '../../infra/modelica_models/model-metadata.mjs';

// Use the publication policy in this checkout for all selectable revisions.
function referenceSource(repo, path) {
  if (!/^modelica\/(?:Rumoca|packs\/\w+)\//.test(path) || !path.endsWith('.mo') ||
      path.split('/').includes('Resources')) return false;
  const entry=path.match(/^(modelica\/packs\/\w+\/(?:Entities|Systems))\/(\w+)(\/|\.mo$)/);
  if (!entry) return true;
  const [,directory,name,separator] = entry;
  const metadata = modelMetadata(join(repo,directory),name+(separator==='/' ? '/model.json' : '.json'));
  if (metadata.tags?.includes('Game')) return false;
  if (separator !== '/') return true;
  const sidecar = path.slice(entry[0].length).replace(/\.mo$/,'.json');
  return !modelMetadata(join(repo,directory,name),sidecar).tags?.includes('Game');
}

function previewFiles(repo) {
  return execFileSync('git', ['ls-files','--cached','--others','--exclude-standard','-z','--','modelica'],
    {cwd:repo,encoding:'utf8'}).split('\0')
    .filter(path => referenceSource(repo,path) && existsSync(join(repo,path))).sort();
}

function parseHeaders(files, read) {
  const entries = new Map();
  if (!files.length) return entries;
  const rows = runCodegen(['--reference'], {
    input:JSON.stringify(files.map(path => [path,read(path)])),
    encoding:'utf8', stdio:['pipe','pipe','inherit'], maxBuffer:128*1024*1024,
  }).trimEnd().split('\n');
  if (rows.length !== files.length) throw Error('Incomplete Modelica reference headers');
  for (const [index,path] of files.entries()) {
    for (const [id,entry] of describeAst(JSON.parse(rows[index]),path)) entries.set(id,entry);
  }
  return entries;
}

// One compiler pass supplies both the launch catalog and its matching reference.
const current = new Map();
export function referenceEntries(repo) {
  if (!current.has(repo)) {
    current.set(repo,parseHeaders(previewFiles(repo),path => readFileSync(join(repo,path),'utf8')));
  }
  return current.get(repo);
}

// A view fetches one namespace, never all the component tables and documentation at once.
// The files are published only gzip-compressed; fetchDocumentation unpacks them.
export function writeHeaders(directory,entries) {
  const groups = new Map(), index = [];
  for (const entry of entries.values()) {
    const {id,parent,path,kind,description} = entry;
    index.push({id,parent,path,kind,description});
    const name = documentGroup(id);
    if (!groups.has(name)) groups.set(name,[]);
    groups.get(name).push(entry);
  }
  mkdirSync(directory,{recursive:true});
  for (const [name,rows] of [['index',index],...groups]) {
    writeFileSync(join(directory,name+'.json.gz'),gzipSync(JSON.stringify(rows),{level:constants.Z_BEST_COMPRESSION}));
  }
}

function publishSources(repo,out,revision,paths,changes = new Map()) {
  for (const path of paths) {
    const filename = join(out,'ref',revision,path);
    mkdirSync(dirname(filename),{recursive:true});
    if (changes.has(path)) writeFileSync(filename,changes.get(path));
    else copyFileSync(join(repo,path),filename);
  }
}

function linkResources(out,entries) {
  const catalog = join(out,'catalog.json');
  if (!existsSync(catalog)) return;
  const published = new Map();
  for (const item of JSON.parse(readFileSync(catalog,'utf8'))) {
    const owner = item.model.split('.').slice(0,-1).join('.');
    for (const {name,url} of item.resources ?? []) {
      const uri = 'modelica://'+owner+'/Resources/Visualization/'+name;
      published.set(uri,name.endsWith('.glb') ? url+'.gz' : url);
    }
  }
  for (const entry of entries.values()) {
    const html = (entry.info ?? '')+(entry.revisions ?? '');
    if (html.includes('/Resources/')) entry.resources = [...published].filter(([uri]) => html.includes(uri));
  }
}

function currentDocumentation(repo,out) {
  const entries = referenceEntries(repo);
  linkResources(out,entries);
  writeHeaders(join(out,'documentation'),entries);
  return entries;
}

export function buildReference({repo, out, browserSource, mainRef = 'HEAD'}) {
  const git = (...args) => execFileSync('git', args, {cwd: repo, encoding: 'utf8'});
  const tags = git('tag', '--list', '--sort=-version:refname', 'v*').trim().split('\n').filter(Boolean);
  const candidates = [
    {name: 'main', ref: mainRef},
    ...tags.map(name => ({name, ref: 'refs/tags/' + name})),
  ];
  const versions = [];
  const inventories = new Map();
  const directory = join(out,'ref');
  mkdirSync(directory,{recursive:true});
  for (const {name,ref} of candidates) {
    const revision = git('rev-parse','--verify',ref+'^{commit}').trim();
    if (!inventories.has(revision)) {
      const files = git('ls-tree','-r','--name-only','-z',revision,'--','modelica').split('\0')
        .filter(path => referenceSource(repo,path));
      inventories.set(revision,files);
      if (files.length) writeFileSync(join(directory,revision+'.json'),JSON.stringify(files));
    }
    if (inventories.get(revision).length) versions.push({name,revision});
  }
  if (versions[0]?.name !== 'main') throw Error('The main revision has no Modelica sources');
  const entries = currentDocumentation(repo,out);
  const main = versions[0];
  const paths = new Set(inventories.get(main.revision));
  const changed = new Set(git('diff','--name-only','--no-renames','-z',main.revision,'--','modelica')
    .split('\0').filter(path => paths.has(path)));
  const overrides = new Map();
  if (changed.size) {
    // A release can name a different commit for the main reference than for its catalog.
    const snapshot = new Map([...entries].filter(([,entry]) => paths.has(entry.path) && !changed.has(entry.path)));
    for (const path of changed) overrides.set(path,git('show',main.revision+':'+path));
    for (const [id,entry] of parseHeaders([...changed],path => overrides.get(path))) snapshot.set(id,entry);
    linkResources(out,snapshot);
    writeHeaders(join(out,'main-reference'),snapshot);
  }
  publishSources(repo,out,main.revision,paths,overrides);
  main.documentation = changed.size ? 'main-reference' : 'documentation';
  copyBrowser(browserSource,out);
  writeFileSync(join(out,'versions.json'),JSON.stringify(versions));
  console.log('Built Modelica source indexes for '+versions.length+' Git versions');
}

function copyBrowser(browserSource,out) {
  for (const file of ['reference.html','reference.mjs','reference-sources.mjs']) {
    copyFileSync(join(browserSource,file),join(out,file));
  }
}

// A preview may contain models newer than the published Git revision. Serve
// the exact sources used to build its catalog, including uncommitted classes.
export function buildPreviewReference({repo, out, browserSource, runtime}) {
  const files = previewFiles(repo);
  currentDocumentation(repo,out);
  const directory = join(out,'ref');
  publishSources(repo,out,'local',files);
  writeFileSync(join(directory,'local.json'),JSON.stringify(files));
  writeFileSync(join(out,'versions.json'),JSON.stringify([
    {name:'main', revision:'local', local:true, documentation:'documentation'}
  ]));
  if (runtime) writeFileSync(join(out,'reference-runtime.json'),JSON.stringify({directory:runtime}));
  copyBrowser(browserSource,out);
}
