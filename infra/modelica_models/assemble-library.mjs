import {cp, mkdir, mkdtemp, readFile, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {basename, dirname, join, relative, resolve} from 'node:path';
import {fileURLToPath} from 'node:url';

const workspace = new URL('../../Cargo.toml', import.meta.url);
const library = new URL('../../modelica/', import.meta.url);
const core = fileURLToPath(new URL('Rumoca', library));
export const builtinSourcePacks = [
  fileURLToPath(new URL('packs/RumPakStd/source-pack.json', library))
];

export const citiesSourcePack = fileURLToPath(new URL('packs/RumPakCities/source-pack.json', library));

async function readPacks(manifests) {
  const packs = await Promise.all(manifests.map(async file => {
    const manifest = resolve(file);
    const source = dirname(manifest);
    return {...JSON.parse(await readFile(manifest, 'utf8')), source};
  }));
  const version = packs.some(pack => pack.requiresRumoca !== undefined)
    ? /^\[workspace\.package\]\nversion = "([^"]+)"/m.exec(await readFile(workspace, 'utf8'))?.[1]
    : undefined;
  const ids = new Set();
  const packages = new Set(['rumoca']);
  for (const pack of packs) {
    if (typeof pack.id !== 'string' || !pack.id || ids.has(pack.id))
      throw Error('Missing or duplicate source pack ID: ' + pack.id);
    if (!/^[A-Za-z_]\w*$/.test(pack.package) || basename(pack.source) !== pack.package)
      throw Error('The folder and Modelica package must have the same name for source pack ' + pack.id);
    const namespace = pack.package.toLowerCase();
    if (packages.has(namespace)) throw Error('Duplicate Modelica package: ' + pack.package);
    if (pack.requiresRumoca !== undefined && pack.requiresRumoca !== version)
      throw Error(pack.id + ' requires Rumoca ' + pack.requiresRumoca + ', found ' + version);
    await readFile(join(pack.source, 'package.mo'), 'utf8');
    ids.add(pack.id);
    packages.add(namespace);
  }
  for (const pack of packs) for (const dependency of pack.requires ?? []) {
    if (!ids.has(dependency)) throw Error(pack.id + ' requires source pack ' + dependency);
  }
  return packs;
}

async function stagePackage(destination, source, includeTests) {
  const target = join(destination, basename(source));
  await cp(source, target, {recursive: true,
    filter: path => includeTests || relative(source, path) !== 'Tests'});
  if (includeTests) return;
  const order = join(target, 'package.order');
  const contents = await readFile(order, 'utf8').catch(error => {
    if (error.code !== 'ENOENT') throw error;
  });
  if (contents !== undefined) {
    const lines = contents.split(/\r?\n/);
    await writeFile(order, lines.filter(line => line.trim() !== 'Tests').join('\n'));
  }
}

export async function assembleLibrary(output, manifests = [], {includeTests = false} = {}) {
  const destination = resolve(output);
  const packs = await readPacks(manifests);
  await mkdir(destination);
  await stagePackage(destination, core, includeTests);
  for (const pack of packs) await stagePackage(destination, pack.source, includeTests);
  return packs.map(pack => pack.id);
}

export async function withBuiltinLibrary(run, additionalPacks = []) {
  const scratch = await mkdtemp(join(tmpdir(), 'rumoca-library-'));
  const library = join(scratch, 'modelica');
  try {
    await assembleLibrary(library, [...builtinSourcePacks, ...additionalPacks], {includeTests: true});
    return await run(library);
  } finally {
    await rm(scratch, {recursive: true, force: true});
  }
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const [output, ...args] = process.argv.slice(2);
  if (!output) throw Error('Usage: node infra/modelica_models/assemble-library.mjs NEW_DIRECTORY [--builtin] [SOURCE_PACK.json ...]');
  const includeBuiltin = args.includes('--builtin');
  const manifests = args.filter(arg => arg !== '--builtin');
  if (includeBuiltin) manifests.unshift(...builtinSourcePacks);
  const packs = await assembleLibrary(output, manifests, {includeTests: manifests.length > 0});
  console.log('Assembled ' + resolve(output) + ' with ' + (packs.join(', ') || 'core only'));
}
