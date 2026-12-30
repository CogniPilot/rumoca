import {existsSync, readFileSync, readdirSync} from 'node:fs';
import {join} from 'node:path';

export function modelMetadata(folder, file = 'model.json') {
  const path = join(folder, file);
  return existsSync(path) ? JSON.parse(readFileSync(path, 'utf8')) : {};
}

// Published driver bindings and sound curves come from the same Controls model.
export function drivingMetadata(generated, metadata) {
  const panel = metadata.spawn?.driverPanel;
  if (!panel) return metadata;
  if (!/^[a-z][a-z0-9_-]*$/.test(panel)) throw Error('Invalid driver panel ' + panel);
  const {controls, readouts, audio} = JSON.parse(readFileSync(join(generated, panel + '.json'), 'utf8'));
  if (!controls?.length || !readouts || !Array.isArray(audio)) throw Error('Incomplete driver panel ' + panel);
  const driverInputs = controls.map(control => control.id);
  return {...metadata, spawn: {...metadata.spawn, driverInputs}, driver: {controls, readouts}, audio};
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

export function visualFiles(directory, metadata) {
  if (!existsSync(directory)) return [];
  const files = readdirSync(directory, {withFileTypes: true}).filter(f => f.isFile()).map(f => f.name);
  const scene = metadata.preview?.scene;
  if (scene?.includes('/')) {
    if (!/^[\w.-]+(?:\/[\w.-]+)*\.glb$/.test(scene) || scene.split('/').includes('..'))
      throw Error('Invalid scene path in ' + directory);
    if (existsSync(join(directory, scene))) {
      // A nested preview can have a companion skinned scene in the same pack.
      const prefix = scene.slice(0, scene.lastIndexOf('/') + 1);
      const siblings = readdirSync(join(directory, prefix), {withFileTypes:true});
      for (const entry of siblings) {
        if (entry.isFile() && /^[\w.-]+\.glb$/.test(entry.name)) files.push(prefix + entry.name);
      }
    }
  }
  return files;
}

// Entity meshes and world layers travel with the pack in both hosts.
// A world can also consist entirely of procedural geometry or tiles.
export function checkVisuals(folder, metadata, files, entity) {
  const {preview = {}, visualization = {}} = metadata;
  if (preview.asset || preview.exampleAsset || preview.simAsset)
    throw Error('Use a pack-relative preview.scene in ' + folder);
  if (!entity && preview.simFolder) return;
  const scene = preview.scene ?? visualization.glb;
  const required = [...(preview.layers ?? [])];
  if (scene) required.push(scene);
  else if (entity && !required.length) required.push(folder + '.glb');
  if (preview.tiles) required.push(preview.tiles);
  for (const file of required) {
    if (!files.includes(file)) throw Error('Missing Resources/Visualization/' + file + ' in ' + folder);
  }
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
