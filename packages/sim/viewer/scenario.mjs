import {heldVessel, noEntity, worlds as presented} from './worlds.mjs';

export function adapterFor(world, entity) {
  const systems = world?.systems;
  return entity?.variants?.find(({model}) => systems?.[model]?.length === 0)?.model;
}

export function missingServices(world, entity) {
  const checks = (entity?.variants ?? []).map(({model}) => world?.systems?.[model]).filter(Boolean);
  return checks.sort((a,b) => a.length - b.length)[0];
}

// Only compiled EarthWorld bindings can be launched as live systems. Hosts
// with additional controllers or a held vessel opt in through their table.
export function simWorlds(catalog, table = presented) {
  const entities = new Map(catalog.filter(e => e.kind === 'Entities').map(e => [e.key, e]));
  const result = [];
  for (const entry of catalog) {
    if (entry.kind !== 'Worlds' || !entry.systems) continue;
    const id = Object.keys(table).find(key =>
      [table[key].model, table[key].previousModel].includes(entry.model));
    if (!id) continue;
    const host = table[id];
    const bindings = new Map(), labels = new Map();
    if (host.vessel) {
      bindings.set(heldVessel, null);
      labels.set(heldVessel, host.vessel);
    }
    for (const [system, name] of Object.entries(host.entities ?? {})) {
      if (host.previewOnly?.includes(system)) continue;
      const entity = entities.get(name);
      const model = adapterFor(entry, entity);
      if (!model) continue;
      bindings.set(system, model);
      labels.set(system, entity.name);
    }
    if (bindings.size) result.push({id, name: entry.name, model: entry.model, environment:entry.environment, points:entry.spawnPoints ?? [], bindings, labels});
  }
  return result;
}

export function emptyScenario(withDefender) {
  const bindings = new Map([[noEntity,null], ...(withDefender?.bindings ?? [])]);
  const labels = new Map([[noEntity,'None'], ...(withDefender?.labels ?? [])]);
  return {id:'empty', model:presented.empty.model, name:'Empty World', points:withDefender?.points ?? [], bindings, labels};
}

const spawnId = /^[a-z0-9-]*$/i;
const scenario = /^model\s+RumocaSimScenario\s+extends\s+Rumoca\.Simulation\.Robotics\.Scenario\s*\(\s*redeclare\s+model\s+Environment\s*=\s*([\w.]+)\s*,\s*redeclare\s+model\s+PlatformType\s*=\s*([\w.]+)\s*\)\s*;\s*parameter\s+Boolean\s+multiplayer\s*=\s*(true|false)\s*;\s*parameter\s+String\s+spawnPoint\s*=\s*"([a-zA-Z0-9-]*)"\s*;\s*end\s+RumocaSimScenario\s*;$/;

function placementFor(world, spawnPoint) {
  if (!spawnPoint) return '';
  const point = world.points?.find(candidate => candidate.id === spawnPoint);
  const position = point?.positionENU;
  const heading = point?.heading ?? Math.PI / 2;
  if (!Array.isArray(position) || position.length !== 3 ||
      !position.every(Number.isFinite) || !Number.isFinite(heading)) {
    throw new Error('Choose an available spawn point.');
  }
  return ',\n    system(spawn(positionENU={' + position.join(',') + '},heading=' + heading + '))';
}

export function writeScenario(world, system, multiplayer, spawnPoint) {
  if (system === noEntity) throw new Error('Choose an entity to export a Modelica scenario.');
  const model = world?.bindings.get(system);
  if (model === null) throw new Error('This world holds its own vessel, so it has no scenario file.');
  if (!model || !spawnId.test(spawnPoint)) throw new Error('Choose a world, a compatible entity and a spawn point.');
  return [
    'model RumocaSimScenario',
    '  extends Rumoca.Simulation.Robotics.Scenario(',
    '    redeclare model Environment = ' + (world.environment ?? world.model) + ',',
    '    redeclare model PlatformType = ' + model + placementFor(world, spawnPoint) + ');',
    '  parameter Boolean multiplayer = ' + (multiplayer ? 'true' : 'false') + ';',
    '  parameter String spawnPoint = "' + spawnPoint + '";',
    'end RumocaSimScenario;',
    '',
  ].join('\n');
}

export function readScenario(source, worlds) {
  const placed = /,\s*system\s*\(\s*spawn\s*\(\s*positionENU\s*=\s*\{[^{}]*\}\s*,\s*heading\s*=\s*[^()]*\)\s*\)/;
  const placement = source.match(placed)?.[0];
  const match = source.trim().replace(placed,'').match(scenario);
  if (!match) throw new Error('Choose a scenario saved from Rumoca Sim.');
  const [, environment, model, multiplayer, spawnPoint] = match;
  const world = worlds.find(candidate => (candidate.environment ?? candidate.model) === environment
    || presented[candidate.id]?.previousModel === environment);
  if (!world) throw new Error('This scenario’s world is unavailable in this viewer.');
  if (placement && placement.replace(/\s/g,'') !== placementFor(world, spawnPoint).replace(/\s/g,'')) {
    throw new Error('The saved coordinates no longer match this world’s spawn point.');
  }
  const adapter = model === 'RumPakStd.Entities.Rdd2.System' ? 'RumPakStd.Entities.Rdd2.Standalone' : model;
  for (const [system, boundModel] of world.bindings) {
    if (adapter === boundModel) return {world: world.id, system, multiplayer: multiplayer === 'true', spawnPoint};
  }
  throw new Error('This scenario’s entity is unavailable in this world.');
}
