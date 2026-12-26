import {existsSync, readFileSync, readdirSync} from 'node:fs';
import {join} from 'node:path';

export function modelMetadata(folder, file = 'model.json') {
  const path = join(folder, file);
  return existsSync(path) ? JSON.parse(readFileSync(path, 'utf8')) : {};
}

export function modelPackages(root) {
  return readdirSync(root, {withFileTypes: true})
    .filter(entry => entry.isDirectory() && existsSync(join(root, entry.name, 'package.mo')))
    .map(({name}) => ({name, folder: join(root, name)}));
}

// This is a publication list. The compiler checks each advertised class in a
// Robotics.Scenario, including inherited interfaces and redeclarations.
export function scenarioAdapters(folder) {
  const {scenarioAdapters = existsSync(join(folder, 'System.mo')) ? ['System'] : []} = modelMetadata(folder);
  if (!Array.isArray(scenarioAdapters) || new Set(scenarioAdapters).size !== scenarioAdapters.length)
    throw Error('Invalid scenarioAdapters in ' + folder);
  for (const name of scenarioAdapters) {
    if (typeof name !== 'string' || !/^[A-Za-z_]\w*$/.test(name) || !existsSync(join(folder, name + '.mo')))
      throw Error('Invalid scenario adapter ' + name + ' in ' + folder);
  }
  return scenarioAdapters;
}

export function placementModel(world, metadata) {
  const model = metadata.placementModel ?? 'World';
  if (!/^[A-Za-z_]\w*$/.test(model)) throw Error('Invalid placement model in ' + world);
  return world.slice(0,world.lastIndexOf('.') + 1) + model;
}

export function placementPoints(folder, metadata = modelMetadata(folder)) {
  if (!metadata.districtSpawns) return metadata.spawnPoints;
  const tiles = modelMetadata(folder, 'Resources/Visualization/' + metadata.preview.tiles);
  const authored = new Map(metadata.spawns.map(p => [p.id, p]));
  return tiles.spawns.map(({id, label, east, north, up, heading}) => ({
    ...metadata.districtSpawns, id, label, positionENU: [east, north, up], heading,
    surfaceOffset: authored.get(id)?.surfaceOffset ?? 0,
  }));
}

// Only completed compiler checks enter the index. A missing variant or world
// is unverified, whereas an empty missing list means a compatible interface.
export function sceneIndex(entries) {
  const variants = new Set();
  const worlds = new Map();
  for (const {world, variant, missing, preview} of entries) {
    if (preview) continue;
    if (!Array.isArray(missing) || missing.some(field => typeof field !== 'string'))
      throw Error('Invalid service list for ' + variant);
    if (!worlds.has(world)) worlds.set(world, new Map());
    const checks = worlds.get(world);
    if (checks.has(variant)) throw Error('Duplicate scene ' + world + ' / ' + variant);
    checks.set(variant, missing);
    variants.add(variant);
  }
  const index = {schema:1, variants:[...variants].sort(), worlds:{}};
  for (const world of [...worlds.keys()].sort()) {
    const checks = worlds.get(world);
    if (checks.size !== variants.size) throw Error('Incomplete scene checks for ' + world);
    const missing = {};
    for (const variant of index.variants) {
      const fields = checks.get(variant);
      if (fields.length) missing[variant] = [...fields].sort();
    }
    index.worlds[world] = missing;
  }
  return index;
}

export function checkedSystems(index, world) {
  if (index.schema !== 1) throw Error('Unsupported scene index version.');
  const missing = index.worlds[world];
  if (!missing) return undefined;
  return Object.fromEntries(index.variants.map(name => [name, missing[name] ?? []]));
}
