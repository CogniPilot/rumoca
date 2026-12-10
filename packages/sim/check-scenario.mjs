import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {readScenario, simWorlds, writeScenario} from './scenario.mjs';

const [viewerPath, libraryPath] = process.argv.slice(2);
if (!viewerPath || !libraryPath) {
  throw new Error('Usage: node packages/sim/check-scenario.mjs OCEAN_CHECKOUT LIBRARY_BUILD');
}
const library = resolve(libraryPath);
const {vehicleCatalog} = await import(pathToFileURL(join(resolve(viewerPath), 'viewer/vehicle-catalog.mjs')));
const vehicles = Object.values(vehicleCatalog);
const catalog = JSON.parse(await readFile(join(library, 'catalog.json'), 'utf8'));
const read = [];
const readSource = entry => {
  read.push(entry.model);
  return readFile(join(library, entry.source), 'utf8');
};

// The built library and the pinned viewer.
const worlds = await simWorlds(catalog, vehicles, readSource);
assert.deepEqual(read, worlds.map(world => world.model), 'only launchable worlds are read');
const ocean = worlds.find(world => world.id === 'ocean');
assert.ok(ocean, 'Ocean is launchable');
assert.equal(ocean.model, 'Rumoca.Worlds.Ocean.World');
assert.deepEqual([...ocean.bindings.keys()].sort(),
  vehicles.filter(vehicle => vehicle.world === 'ocean').map(vehicle => vehicle.id).sort(),
  'every Ocean system of the viewer has a catalog system');
for (const world of worlds) {
  assert.ok(vehicles.some(vehicle => vehicle.world === world.id), world.name + ' has a viewer system');
  for (const system of world.bindings.keys()) {
    for (const multiplayer of [false, true]) {
      const text = writeScenario(world, system, multiplayer, 'harbor-1');
      assert.deepEqual(readScenario(text, worlds), {world: world.id, system, multiplayer, spawnPoint: 'harbor-1'});
    }
  }
}
const listed = new Set(worlds.map(world => world.model));
for (const entry of catalog.filter(candidate => candidate.kind === 'Worlds')) {
  if (!listed.has(entry.model)) console.log('Not launchable in this viewer: ' + entry.name);
}

// A world the library does not have yet is listed as soon as the catalog and the viewer both have it.
const quarry = {id: 'Worlds.Quarry.World', kind: 'Worlds', name: 'Quarry', model: 'Rumoca.Worlds.Quarry.World', variants: []};
const quarryContract = 'model World extends Rumoca.Simulation.PartialEnvironment; end World;';
const withQuarry = [...catalog, quarry];
const quarryDrone = [...vehicles, {id: 'drone', world: 'quarry'}];
const withQuarrySource = source => entry => entry === quarry ? source : readSource(entry);
const quarryWorld = async (source, list = quarryDrone) => (await simWorlds(withQuarry, list, withQuarrySource(source)))
  .find(world => world.id === 'quarry');
assert.deepEqual([...(await quarryWorld(quarryContract)).bindings], [['drone', 'Rumoca.Systems.Multirotor.Rdd2.System']]);
assert.equal(await quarryWorld(quarryContract, vehicles), undefined, 'a world without a viewer system is not listed');
assert.equal(await quarryWorld('model World end World;'), undefined, 'a world without the environment contract is not listed');
assert.equal(await quarryWorld(quarryContract, [...vehicles, {id: 'tram', world: 'quarry'}]), undefined,
  'a viewer system without a catalog system is not bound');

// Scenario files name their world and are refused when they do not fit.
const both = await simWorlds(withQuarry, quarryDrone, withQuarrySource(quarryContract));
const quarryText = writeScenario(both.find(world => world.id === 'quarry'), 'drone', true, '');
assert.match(quarryText, /redeclare model Environment = Rumoca\.Worlds\.Quarry\.World,/);
assert.deepEqual(readScenario(quarryText, both), {world: 'quarry', system: 'drone', multiplayer: true, spawnPoint: ''});
assert.throws(() => readScenario(quarryText, worlds), /world is unavailable/);
assert.throws(() => readScenario(quarryText.replace('Multirotor.Rdd2', 'Sailboat.Hobie16'), both), /system is unavailable in this world/);
assert.throws(() => readScenario(quarryText.replaceAll('RumocaSimScenario', 'OceanScenario'), both), /saved from Rumoca Sim/);
assert.throws(() => writeScenario(ocean, 'tram', false, ''), /compatible system/);
assert.throws(() => writeScenario(ocean, 'drone', false, 'a b'), /spawn point/);
assert.throws(() => writeScenario(undefined, 'drone', false, ''), /Choose a world/);

console.log('Scenario worlds passed: ' + worlds.map(world => world.name + ' (' + world.bindings.size + ' systems)').join(', ') + '.');
