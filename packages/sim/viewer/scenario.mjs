import {heldVessel, noEntity, worlds as presented} from './worlds.mjs';

// A /sim world is a robotics-layer world: Robotics.Scenario constrains its
// Environment to EarthWorld, so a world on the bare Core alone could not be
// placed in a scenario and is not listed.
const environmentContract = /\bextends\s+Rumoca\.Simulation\.Robotics\.EarthWorld\b/;

// The worlds this viewer can launch: the worlds it presents whose model is in
// the catalog, declares the environment contract, and has at least one of its
// systems in the catalog. A world that holds its vessel needs no system: its
// one choice is that vessel. `readSource` returns the Modelica text of a
// catalog entry; it is asked only about worlds that have something to launch.
export async function simWorlds(catalog, readSource, table = presented) {
  // Each system model in the catalog, with the name the catalog gives it.
  const variants = new Map(catalog.flatMap(entry => entry.variants.map(variant => [variant.model, entry.name])));
  const worlds = await Promise.all(catalog.map(async entry => {
    const id = entry.kind === 'Worlds' && Object.keys(table).find(world => table[world].model === entry.model);
    if (!id) return [];
    const {vessel, previewOnly} = table[id];
    // No library system stands behind a held vessel.
    const bindings = vessel ? new Map([[heldVessel, null]]) : new Map(Object.entries(table[id].entities).flatMap(([system, library]) => {
      const model = 'RumPakStd.Entities.' + library + '.System';
      return variants.has(model) && !previewOnly?.includes(system) ? [[system, model]] : [];
    }));
    if (!bindings.size || !environmentContract.test(await readSource(entry))) return [];
    const labels = new Map([...bindings].map(([system, model]) => [system, vessel ?? variants.get(model)]));
    return [{id, name: entry.name, model: entry.model, bindings, labels}];
  }));
  return worlds.flat();
}

export function emptyScenario(withDefender) {
  const bindings = new Map([[noEntity,null], ...(withDefender?.bindings ?? [])]);
  const labels = new Map([[noEntity,'None'], ...(withDefender?.labels ?? [])]);
  return {id:'empty', model:presented.empty.model, name:'Empty World', bindings, labels};
}

const spawnId = /^[a-z0-9-]*$/i;
const scenario = /^model\s+RumocaSimScenario\s+extends\s+Rumoca\.Simulation\.Robotics\.Scenario\s*\(\s*redeclare\s+model\s+Environment\s*=\s*([\w.]+)\s*,\s*redeclare\s+model\s+PlatformType\s*=\s*([\w.]+)\s*\)\s*;\s*parameter\s+Boolean\s+multiplayer\s*=\s*(true|false)\s*;\s*parameter\s+String\s+spawnPoint\s*=\s*"([a-zA-Z0-9-]*)"\s*;\s*end\s+RumocaSimScenario\s*;$/;

export function writeScenario(world, system, multiplayer, spawnPoint) {
  if (system === noEntity) throw new Error('Choose an entity to export a Modelica scenario.');
  const model = world?.bindings.get(system);
  if (model === null) throw new Error('This world holds its own vessel, so it has no scenario file.');
  if (!model || !spawnId.test(spawnPoint)) throw new Error('Choose a world, a compatible entity and a spawn point.');
  return [
    'model RumocaSimScenario',
    '  extends Rumoca.Simulation.Robotics.Scenario(',
    '    redeclare model Environment = ' + world.model + ',',
    '    redeclare model PlatformType = ' + model + ');',
    '  parameter Boolean multiplayer = ' + (multiplayer ? 'true' : 'false') + ';',
    '  parameter String spawnPoint = "' + spawnPoint + '";',
    'end RumocaSimScenario;',
    '',
  ].join('\n');
}

export function readScenario(source, worlds) {
  const match = source.trim().match(scenario);
  if (!match) throw new Error('Choose a scenario saved from Rumoca Sim.');
  const [, environment, model, multiplayer, spawnPoint] = match;
  const world = worlds.find(candidate => candidate.model === environment
    || presented[candidate.id]?.previousModel === environment);
  if (!world) throw new Error('This scenario’s world is unavailable in this viewer.');
  for (const [system, boundModel] of world.bindings) {
    if (model === boundModel) return {world: world.id, system, multiplayer: multiplayer === 'true', spawnPoint};
  }
  throw new Error('This scenario’s entity is unavailable in this world.');
}
