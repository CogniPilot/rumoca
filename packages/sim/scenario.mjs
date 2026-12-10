const systems = {
  hobie: 'Sailboat.Hobie16',
  sloop: 'Sailboat.PilothouseSloop',
  diver: 'Diver.ScubaDiver',
  motorboat: 'Powerboat.SeaRaySundancer320',
  whaler: 'Powerboat.BostonWhaler190',
  drone: 'Multirotor.Rdd2',
  sub: 'Submarine.Piccard',
  whale: 'MarineAnimal.Humpback',
  shark: 'MarineAnimal.GreatWhite',
  manta: 'MarineAnimal.MantaRay',
  gull: 'Bird.HerringGull',
  microduck: 'Humanoid.Microduck',
};

const environmentContract = /\bextends\s+Rumoca\.Simulation\.PartialEnvironment\b/;

// A catalog world is launched under the viewer world of the same name:
// Rumoca.Worlds.Ocean.World is the viewer's "ocean".
function viewerWorld(entry) {
  const match = /^Rumoca\.Worlds\.(\w+)\.World$/.exec(entry.model);
  return entry.kind === 'Worlds' && match ? match[1].toLowerCase() : null;
}

// The worlds this viewer can launch: catalog worlds that have at least one
// system the viewer presents in that world and that declare the environment
// contract. `readSource` returns the Modelica text of a catalog entry; it is
// asked only about worlds that have a system.
export async function simWorlds(catalog, vehicles, readSource) {
  const variants = new Set(catalog.flatMap(entry => entry.variants.map(variant => variant.model)));
  const worlds = await Promise.all(catalog.map(async entry => {
    const id = viewerWorld(entry);
    const bindings = new Map(vehicles.flatMap(vehicle => {
      const model = 'Rumoca.Systems.' + systems[vehicle.id] + '.System';
      return vehicle.world === id && variants.has(model) ? [[vehicle.id, model]] : [];
    }));
    if (!id || !bindings.size || !environmentContract.test(await readSource(entry))) return [];
    return [{id, name: entry.name, model: entry.model, bindings}];
  }));
  return worlds.flat();
}

const spawnId = /^[a-z0-9-]*$/i;
const scenario = /^model\s+RumocaSimScenario\s+extends\s+Rumoca\.Simulation\.Scenario\s*\(\s*redeclare\s+model\s+Environment\s*=\s*([\w.]+)\s*,\s*redeclare\s+model\s+PlatformType\s*=\s*([\w.]+)\s*\)\s*;\s*parameter\s+Boolean\s+multiplayer\s*=\s*(true|false)\s*;\s*parameter\s+String\s+spawnPoint\s*=\s*"([a-zA-Z0-9-]*)"\s*;\s*end\s+RumocaSimScenario\s*;$/;

export function writeScenario(world, system, multiplayer, spawnPoint) {
  const model = world?.bindings.get(system);
  if (!model || !spawnId.test(spawnPoint)) throw new Error('Choose a world, a compatible system and a spawn point.');
  return [
    'model RumocaSimScenario',
    '  extends Rumoca.Simulation.Scenario(',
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
  const world = worlds.find(candidate => candidate.model === environment);
  if (!world) throw new Error('This scenario’s world is unavailable in this viewer.');
  for (const [system, boundModel] of world.bindings) {
    if (model === boundModel) return {world: world.id, system, multiplayer: multiplayer === 'true', spawnPoint};
  }
  throw new Error('This scenario’s system is unavailable in this world.');
}
