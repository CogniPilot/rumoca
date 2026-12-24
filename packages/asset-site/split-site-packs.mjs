import {cp, mkdir, readFile, readdir, rm, writeFile} from 'node:fs/promises';
import {join, resolve, sep} from 'node:path';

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

async function keep(path, filter) {
  const local = join(site, path);
  const original = JSON.parse(await readFile(local, 'utf8'));
  const retained = original.filter(filter);
  if (retained.length === original.length) return;
  await mkdir(resolve(packs, path, '..'), {recursive: true});
  await cp(local, join(packs, path), {errorOnExist: true, force: false});
  await writeFile(local, JSON.stringify(retained));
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
for (const name of await readdir(join(site, reference))) {
  if (!/^[a-f0-9]{40}\.json$/.test(name)) continue;
  await keep(join(reference, name), path => path.startsWith('modelica/Rumoca/')
    || (path.startsWith('modelica/packs/RumPakStd/') && !path.includes('/Worlds/Indianapolis/')));
}

console.log('Staged optional packs for Cloudflare and kept only RumPakStd in the base site.');
