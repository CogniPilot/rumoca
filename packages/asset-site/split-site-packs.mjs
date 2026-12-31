import {cp, mkdir, readFile, readdir, rm, writeFile} from 'node:fs/promises';
import {join, resolve, sep} from 'node:path';
import {constants, gunzipSync, gzipSync} from 'node:zlib';

const [siteFolder, packsFolder] = process.argv.slice(2);
if (!siteFolder || !packsFolder) {
  throw Error('Usage: node packages/asset-site/split-site-packs.mjs BUILT_SITE OPTIONAL_PACKS_OUTPUT');
}
const site = resolve(siteFolder);
const packs = resolve(packsFolder);
if (packs === site || packs.startsWith(site + sep)) throw Error('Stage the optional packs outside the base site.');

async function move(path) {
  const output = join(packs, path);
  await mkdir(resolve(output, '..'), {recursive: true});
  await cp(join(site, path), output, {recursive: true, errorOnExist: true, force: false});
  await rm(join(site, path), {recursive: true});
}

async function keep(path, filter, dropEmpty = false) {
  const local = join(site, path), packed = path.endsWith('.gz');
  const bytes = await readFile(local);
  const original = JSON.parse(packed ? gunzipSync(bytes) : bytes);
  const retained = original.filter(filter);
  if (retained.length === original.length) return;
  if (!retained.length && dropEmpty) return move(path);
  await mkdir(resolve(packs, path, '..'), {recursive: true});
  await cp(local, join(packs, path), {errorOnExist: true, force: false});
  const text = JSON.stringify(retained);
  await writeFile(local, packed ? gzipSync(text, {level: constants.Z_BEST_COMPRESSION}) : text);
}

const catalog = 'library/catalog.json';
const isStandard = entry => entry.model.startsWith('RumPakStd.');
const optional = JSON.parse(await readFile(join(site, catalog), 'utf8')).filter(entry => !isStandard(entry));
if (!optional.some(entry => entry.model === 'RumPakCities.Worlds.Indianapolis.World')) {
  throw Error('The built site has no Indianapolis world in RumPakCities.');
}
await mkdir(packs);
for (const {id} of optional) {
  if (!/^[A-Za-z_]\w*(?:\.[A-Za-z_]\w*)+$/.test(id)) throw Error('Invalid catalog model ID: ' + id);
  await move(join('library/models', id));
}
await move('sim/indianapolis.html');
await move('sim/runtime/indianapolis');
await keep(catalog, isStandard);

const reference = 'library/ref';
const baseSource = path => path.startsWith('modelica/Rumoca/')
  || (path.startsWith('modelica/packs/RumPakStd/') && !path.includes('/Worlds/Indianapolis/'));
for (const name of await readdir(join(site, reference))) {
  if (/^(?:local|[a-f0-9]{40})\.json$/.test(name)) {
    await keep(join(reference,name), baseSource);
  } else if (/^(?:local|[a-f0-9]{40})$/.test(name)) {
    const directory = join(reference,name);
    for (const path of await readdir(join(site,directory),{recursive:true})) {
      if (path.endsWith('.mo') && !baseSource(path.split(sep).join('/'))) await move(join(directory,path));
    }
  }
}

// A release can build its catalog and its main reference from different revisions.
for (const name of await readdir(join(site,'library'))) {
  if (name !== 'documentation' && name !== 'main-reference') continue;
  const directory = join('library',name);
  for (const file of await readdir(join(site,directory))) {
    if (file.endsWith('.json.gz')) await keep(join(directory,file),entry => baseSource(entry.path),true);
  }
}

console.log('Staged optional packs for Cloudflare and kept only RumPakStd in the base site.');
