import {cp, mkdir, mkdtemp, readFile, readdir, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {basename, dirname, join, relative, resolve, sep} from 'node:path';
import {fileURLToPath} from 'node:url';
import {categorizedWorlds} from './model-metadata.mjs';

const core = fileURLToPath(new URL('../modelica/Rumoca', import.meta.url));
export const builtinSourcePacks = ['entities', 'worlds', 'shared'].map(
  name => fileURLToPath(new URL(name + '/source-pack.json', import.meta.url))
);

async function readPacks(manifests) {
  const packs = await Promise.all(manifests.map(async file => {
    const path = resolve(file);
    return {...JSON.parse(await readFile(path, 'utf8')), base: dirname(path)};
  }));
  const ids = new Set();
  for (const pack of packs) {
    if (typeof pack.id !== 'string' || ids.has(pack.id)) throw Error('Missing or duplicate source pack id');
    ids.add(pack.id);
  }
  for (const pack of packs) for (const dependency of pack.requires ?? []) {
    if (!ids.has(dependency)) throw Error(pack.id + ' requires source pack ' + dependency);
  }
  return packs;
}

function mountEntries(packs) {
  const locations = new Set();
  return packs.flatMap(pack => [...pack.packages ?? [], ...pack.resources ?? []].map(entry => {
    if (!/^[A-Za-z_]\w*(?:\/[A-Za-z_]\w*)*$/.test(entry.target) || locations.has(entry.target))
      throw Error('Invalid or duplicate destination in ' + pack.id);
    const source = resolve(pack.base, entry.source);
    if (relative(pack.base, source).split(sep)[0] === '..') throw Error('Package source is outside ' + pack.id);
    locations.add(entry.target);
    return {...entry, source};
  }));
}

const orderNames = text => text.split(/\r?\n/).map(line => line.trim()).filter(Boolean);

async function stageEntry(destination, entry) {
  const options = {recursive: true, dereference: true, force: false, errorOnExist: true};
  const target = join(destination, entry.target);
  if (entry.categorized) {
    const order = orderNames(await readFile(join(entry.source, 'package.order'), 'utf8'));
    const worlds = categorizedWorlds(entry.source);
    await mkdir(target, {recursive: true});
    for (const file of ['package.mo', 'package.order']) {
      await cp(join(entry.source, file), join(target, file), options);
    }
    for (const name of order) {
      const matches = worlds.filter(world => world.name === name);
      if (matches.length !== 1) throw Error('Expected exactly one source folder for world ' + name);
      await cp(matches[0].folder, join(target, name), options);
    }
    return;
  }
  if (entry.orderedPackage) {
    const order = orderNames(await readFile(join(entry.source, 'package.order'), 'utf8'));
    const members = new Set(['package.mo', 'package.order', 'Resources', ...order, ...order.map(name => name + '.mo')]);
    options.filter = path => path === entry.source || members.has(relative(entry.source, path).split(sep)[0]);
  }
  await cp(entry.source, target, options);
}

export async function assembleLibrary(output, manifests = [], {includeTests = false} = {}) {
  const destination = resolve(output);
  const packs = await readPacks(manifests);
  const entries = mountEntries(packs).sort((a, b) => a.target.split('/').length - b.target.split('/').length);
  await mkdir(destination);
  const packagedCore = join(destination, 'Rumoca');
  await cp(core, packagedCore, {recursive: true, filter: path => includeTests || relative(core, path) !== 'Tests'});
  if (includeTests) await stageContentTests(packagedCore);
  const order = join(packagedCore, 'package.order');
  const coreOrder = orderNames(await readFile(order, 'utf8')).filter(name => includeTests || name !== 'Tests');
  for (const entry of entries) {
    await stageEntry(destination, entry);
    if (/^Rumoca\/\w+$/.test(entry.target)) coreOrder.push(basename(entry.target));
  }
  await writeFile(order, coreOrder.join('\n') + '\n');
  return packs.map(pack => pack.id);
}

async function stageContentTests(packagedCore) {
  const source = fileURLToPath(new URL('./tests/', import.meta.url));
  const target = join(packagedCore, 'Tests');
  const entries = await readdir(source, {withFileTypes: true});
  const classes = entries.flatMap(entry => entry.isDirectory() ? [entry.name] :
    entry.name.endsWith('.mo') ? [basename(entry.name, '.mo')] : []);
  for (const {name} of entries) {
    await cp(join(source, name), join(target, name), {recursive: true, force: false, errorOnExist: true});
  }
  const order = join(target, 'package.order');
  const names = orderNames(await readFile(order, 'utf8')).concat(classes.sort());
  await writeFile(order, names.join('\n') + '\n');
}

export async function withBuiltinLibrary(run) {
  const scratch = await mkdtemp(join(tmpdir(), 'rumoca-library-'));
  const library = join(scratch, 'modelica');
  try {
    await assembleLibrary(library, builtinSourcePacks, {includeTests: true});
    return await run(library);
  } finally {
    await rm(scratch, {recursive: true, force: true});
  }
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const [output, ...args] = process.argv.slice(2);
  if (!output) throw Error('Usage: node content/assemble-library.mjs NEW_DIRECTORY [--builtin] [SOURCE_PACK.json ...]');
  const includeBuiltin = args.includes('--builtin');
  const manifests = args.filter(arg => arg !== '--builtin');
  if (includeBuiltin) manifests.unshift(...builtinSourcePacks);
  const packs = await assembleLibrary(output, manifests, {includeTests: includeBuiltin});
  console.log('Assembled ' + resolve(output) + ' with ' + (packs.join(', ') || 'core only'));
}
