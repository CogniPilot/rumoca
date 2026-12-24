import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {emptyScenario, readScenario, simWorlds, writeScenario} from './viewer/scenario.mjs';
import {heldVessel, noEntity, worlds as presented} from './viewer/worlds.mjs';

const [viewerPath, libraryPath] = process.argv.slice(2);
if (!viewerPath || !libraryPath) {
  throw new Error('Usage: node packages/sim/check-scenario.mjs OCEAN_CHECKOUT LIBRARY_BUILD');
}
const library = resolve(libraryPath);
const {vehicleCatalog} = await import(pathToFileURL(join(resolve(viewerPath), 'viewer/vehicle-catalog.mjs')));
const catalog = JSON.parse(await readFile(join(library, 'catalog.json'), 'utf8'));
const read = [];
const readSource = entry => {
  read.push(entry.model);
  return readFile(join(library, entry.source), 'utf8');
};

// Preview-only robots require a local runner and cannot be instantiated from a saved Scenario.
for (const [id, world] of Object.entries(presented).filter(([id]) => id === 'ocean')) {
  assert.deepEqual(Object.keys(world.entities).sort(),
    Object.values(vehicleCatalog).filter(vehicle => vehicle.world === id && !vehicle.previewOnly).map(vehicle => vehicle.id).sort(),
    id + ' lists the systems the viewer presents in it');
}

// The built library and the world table.
const worlds = await simWorlds(catalog, readSource);
assert.deepEqual(read, worlds.map(world => world.model), 'only launchable worlds are read');
const ocean = worlds.find(world => world.id === 'ocean');
assert.ok(ocean, 'Ocean is launchable');
assert.equal(ocean.model, 'RumPakStd.Worlds.Ocean.World');
assert.deepEqual([...ocean.bindings.keys()].sort(), Object.keys(presented.ocean.entities).sort(),
  'every Ocean system of the viewer has a catalog system');
const city = worlds.find(world => world.id === 'city');
assert.ok(city, 'City is launchable');
assert.deepEqual([...city.bindings], [['defender', 'RumPakStd.Entities.Defender110.System']]);
assert.deepEqual([...city.labels], [['defender', 'Defender 110']]);
const indianapolis = worlds.find(world => world.id === 'indianapolis');
if (indianapolis) {
  assert.equal(indianapolis.model, 'RumPakCities.Worlds.Indianapolis.World');
  const saved = writeScenario(indianapolis, 'defender', false, 'washington');
  const oldSaved = saved.replace(indianapolis.model, presented.indianapolis.previousModel);
  assert.deepEqual(readScenario(oldSaved, worlds),
    {world: 'indianapolis', system: 'defender', multiplayer: false, spawnPoint: 'washington'});
}
const empty = worlds.find(world => world.id === 'empty');
assert.ok(empty, 'Empty World is launchable');
assert.deepEqual([...empty.bindings], [['defender', 'RumPakStd.Entities.Defender110.System']]);
assert.deepEqual([...emptyScenario().bindings], [[noEntity, null]]);
assert.deepEqual([...emptyScenario(empty).bindings.keys()], [noEntity, 'defender']);
assert.throws(() => writeScenario(emptyScenario(empty), noEntity, false, ''), /choose an entity/i);
assert.equal(ocean.labels.get('hobie'), 'Hobie 16');
// The model basin holds its vessel: one choice, with no library system behind it and no scenario file.
const basin = worlds.find(world => world.id === 'basin');
assert.ok(basin, 'the model basin is launchable');
assert.equal(basin.model, 'RumPakStd.Worlds.IihrWaveBasin.World');
assert.deepEqual([...basin.bindings], [[heldVessel, null]]);
assert.deepEqual([...basin.labels], [[heldVessel, 'ONR Tumblehome']]);
assert.throws(() => writeScenario(basin, heldVessel, false, ''), /holds its own vessel/);
for (const world of worlds.filter(world => world !== basin)) {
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

// A world is listed as soon as the catalog and the world table both have it.
const quarry = {id: 'Worlds.Quarry.World', kind: 'Worlds', name: 'Quarry', model: 'RumPakStd.Worlds.Quarry.World', variants: []};
const quarryContract = 'model World extends Rumoca.Simulation.Robotics.EarthWorld; end World;';
const withQuarry = [...catalog, quarry];
const quarryTable = systems => ({...presented, quarry: {model: quarry.model, page: './worlds/quarry/', entities: systems}});
const drone = {drone: 'Rdd2'};
const withQuarrySource = source => entry => entry === quarry ? source : readSource(entry);
const quarryWorld = async (source, systems = drone, list = withQuarry) =>
  (await simWorlds(list, withQuarrySource(source), quarryTable(systems))).find(world => world.id === 'quarry');
assert.deepEqual([...(await quarryWorld(quarryContract)).bindings], [['drone', 'RumPakStd.Entities.Rdd2.System']]);
assert.equal(await quarryWorld(quarryContract, {}), undefined, 'a world without a system is not listed');
assert.equal(await quarryWorld('model World end World;'), undefined, 'a world without the environment contract is not listed');
assert.equal(await quarryWorld(quarryContract, {tram: 'Rail.Tram'}), undefined, 'a system without a catalog system is not bound');
assert.equal(await quarryWorld(quarryContract, drone, catalog), undefined, 'a world the catalog does not have is not listed');
// A world that holds its vessel is listed without a system, and still needs the contract and the catalog.
const holding = async (source, list = withQuarry) => (await simWorlds(list, withQuarrySource(source),
  {...presented, quarry: {model: quarry.model, page: './quarry.html', vessel: 'Dumper'}})).find(world => world.id === 'quarry');
assert.deepEqual([...(await holding(quarryContract)).labels], [[heldVessel, 'Dumper']]);
assert.equal(await holding('model World end World;'), undefined, 'a holding world without the environment contract is not listed');
assert.equal(await holding(quarryContract, catalog), undefined, 'a holding world the catalog does not have is not listed');

// Scenario files name their world and are refused when they do not fit.
const both = await simWorlds(withQuarry, withQuarrySource(quarryContract), quarryTable(drone));
const quarryText = writeScenario(both.find(world => world.id === 'quarry'), 'drone', true, '');
assert.match(quarryText, /redeclare model Environment = RumPakStd\.Worlds\.Quarry\.World,/);
assert.deepEqual(readScenario(quarryText, both), {world: 'quarry', system: 'drone', multiplayer: true, spawnPoint: ''});
assert.throws(() => readScenario(quarryText, worlds), /world is unavailable/);
assert.throws(() => readScenario(quarryText.replace('Rdd2', 'Hobie16'), both), /entity is unavailable in this world/);
assert.throws(() => readScenario(quarryText.replaceAll('RumocaSimScenario', 'OceanScenario'), both), /saved from Rumoca Sim/);
assert.throws(() => writeScenario(ocean, 'tram', false, ''), /compatible entity/);
assert.throws(() => writeScenario(ocean, 'drone', false, 'a b'), /spawn point/);
assert.throws(() => writeScenario(undefined, 'drone', false, ''), /Choose a world/);

console.log('Scenario worlds passed: ' + worlds.map(world => world.name + ' (' + world.bindings.size + ' systems)').join(', ') + '.');
