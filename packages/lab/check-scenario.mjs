import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {placementCatalog} from './viewer/catalog-placements.mjs';
import {adapterFor, emptyScenario, heldVessel, noEntity, readScenario, simWorlds, writeScenario} from './viewer/scenario.mjs';
import presented from './viewer/world-hosts.json' with {type:'json'};

const [viewerPath, libraryPath] = process.argv.slice(2);
if (!viewerPath || !libraryPath) {
  throw new Error('Usage: node packages/lab/check-scenario.mjs OCEAN_CHECKOUT LIBRARY_BUILD');
}
const library = resolve(libraryPath);
const {vehicleCatalog} = await import(pathToFileURL(join(resolve(viewerPath), 'viewer/vehicle-catalog.mjs')));
const catalog = JSON.parse(await readFile(join(library, 'catalog.json'), 'utf8'));
// Preview-only robots require a local runner and cannot be instantiated from a saved Scenario.
for (const [id, world] of Object.entries(presented).filter(([id]) => id === 'ocean')) {
  assert.deepEqual(Object.keys(world.entities).filter(key => !world.previewOnly?.includes(key)).sort(),
    Object.values(vehicleCatalog).filter(vehicle => vehicle.world === id && !vehicle.previewOnly).map(vehicle => vehicle.id).sort(),
    id + ' lists the systems the viewer presents in it');
}

// The built library and the world table.
const worlds = simWorlds(catalog);
const ocean = worlds.find(world => world.id === 'ocean');
assert.ok(ocean, 'Ocean is launchable');
assert.equal(ocean.model, 'RumPakStd.Worlds.Ocean.World');
assert.deepEqual([...ocean.bindings.keys()].sort(), Object.keys(presented.ocean.entities).filter(key => !presented.ocean.previewOnly?.includes(key)).sort(),
  'every Ocean system of the viewer has a catalog system');
const city = worlds.find(world => world.id === 'city');
assert.ok(city, 'City is launchable');
const street = writeScenario(city, 'defender', false, 'street');
assert.match(street,/system\(spawn\(positionENU=\{0,-4,0\},heading=0\)\)/);
assert.deepEqual(readScenario(street.replaceAll('\n','\r\n').replace('spawn(', 'spawn ( '),worlds),
  readScenario(street,worlds));
assert.throws(() => readScenario(street.replace('heading=0)', 'heading=0),pilot(enabled=true)'),worlds),
  /saved from Rumoca Lab/);
assert.throws(() => readScenario(street.replace('parameter Boolean', 'parameterBoolean'),worlds),
  /saved from Rumoca Lab/);
assert.throws(() => writeScenario(city,'defender',false,'sea'),/spawn point/);
assert.throws(() => readScenario(street.replace('0,-4,0','0,-7,0'),worlds),/coordinates/);
assert.throws(() => readScenario(street.replace('heading=0','heading=1'),worlds),/coordinates/);
assert.throws(() => readScenario(street.replace('"street"','"default"'),worlds),/coordinates/);
assert.deepEqual(readScenario(street.replace('0,-4,0','0.0, -4e0, +0').replace('heading=0','heading=-0.0'),worlds),
  readScenario(street,worlds));
assert.throws(() => readScenario(street.replace('0,-4,0','0,-4,0+0'),worlds),/saved from Rumoca Lab/);
assert.throws(() => readScenario(street.replace('0,-4,0','0,-4,0,0'),worlds),/saved from Rumoca Lab/);
const pose = street.match(/,\s*system\(spawn.*?\)\)/)[0];
const legacyStreet = street.replace(pose,'').trim();
assert.equal(readScenario(legacyStreet,worlds).spawnPoint,'street');
assert.throws(() => readScenario(legacyStreet + pose,worlds),/saved from Rumoca Lab/);
assert.deepEqual([...city.bindings], [['defender', 'RumPakStd.Entities.Defender110.System']]);
assert.deepEqual([...city.labels], [['defender', 'Defender 110']]);
const indianapolis = worlds.find(world => world.id === 'indianapolis');
if (indianapolis) {
  assert.equal(indianapolis.model, 'RumPakCities.Worlds.Indianapolis.World');
  const saved = writeScenario(indianapolis, 'defender', false, 'washington');
  const oldSaved = saved.replace(indianapolis.model, 'RumPakStd.Worlds.Indianapolis.World');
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
      for (const spawnPoint of ['',...world.points.map(point => point.id)]) {
        const text = writeScenario(world, system, multiplayer, spawnPoint);
        assert.deepEqual(readScenario(text, worlds), {world: world.id, system, multiplayer, spawnPoint});
      }
    }
  }
}
function checkExports(hosts) {
  const all = placementCatalog(catalog, hosts);
  assert.equal(all.length, catalog.filter(entry => entry.kind === 'Worlds').length);
  const entities = catalog.filter(item => item.kind === 'Entities' && !item.libraryOnly);
  let count = 0;
  for (const world of all) {
    const choices = new Map([...world.choices].map(([key, choice]) => [choice.entity, key]));
    for (const entity of entities) {
      const system = choices.get(entity);
      assert.ok(system, world.id + ' lists ' + entity.name);
      const adapter = adapterFor(world.entry, entity);
      assert.equal(world.bindings.get(system), adapter);
      if (!adapter) continue;
      for (const {id:spawnPoint} of world.points) {
        for (const multiplayer of [false,true]) {
          const text = writeScenario(world, system, multiplayer, spawnPoint);
          assert.ok(text.includes('redeclare model Environment = ' + (world.entry.environment ?? world.model) + ','));
          assert.deepEqual(readScenario(text,all),{world:world.id,system,multiplayer,spawnPoint});
        }
        count++;
      }
    }
  }
  return count;
}
const nativeExports = checkExports(simWorlds(catalog));
assert.equal(checkExports([]), nativeExports);
console.log(nativeExports + ' compatible placements saved and reopened with or without host adapters.');

// An indirect EarthWorld subclass can be checked without loading any source in the browser.
const quarry = {id:'Worlds.Quarry.World', key:'Quarry', kind:'Worlds', name:'Quarry',
  model:'RumPakStd.Worlds.Quarry.World', variants:[]};
const quarryTable = entities => ({...presented, quarry:{model:quarry.model, page:'./quarry/', entities}});
const drone = {drone:'Rdd2'};
const standalone = 'RumPakStd.Entities.Rdd2.Standalone';
const checked = {...quarry, systems:{[standalone]:[]}};
const withQuarry = [...catalog, checked];
const query = (list, table) => simWorlds(list, table).find(world => world.id === 'quarry');
const quarryWorld = query(withQuarry, quarryTable(drone));
assert.deepEqual([...quarryWorld.bindings], [['drone', standalone]]);
assert.equal(query(withQuarry, quarryTable({})), undefined, 'missing entity');
assert.equal(query(catalog, quarryTable(drone)), undefined, 'missing world');
assert.equal(query([...catalog,quarry], quarryTable(drone)), undefined, 'unchecked world');
assert.equal(query(withQuarry, quarryTable({tram:'Tram'})), undefined, 'unchecked system');
assert.equal(query([...catalog,{...quarry,systems:{[standalone]:['air field']}}], quarryTable(drone)),
  undefined, 'missing world service');
const holding = {quarry:{model:quarry.model, page:'./quarry/', vessel:'Dumper'}};
assert.deepEqual([...query(withQuarry, holding).labels], [[heldVessel,'Dumper']]);
assert.equal(query([...catalog,quarry],holding), undefined, 'unchecked holding world');
assert.equal(query(catalog,holding), undefined, 'missing holding world');

const both = simWorlds(withQuarry, quarryTable(drone));
const quarryText = writeScenario(both.find(world => world.id === 'quarry'), 'drone', true, '');
const dock = {id:'dock',positionENU:[1455,-1621,7.75]};
const site = point => ({...quarryWorld,points:[point]});
const dockText = writeScenario(site(dock),'drone',false,dock.id);
assert.ok(dockText.includes('positionENU={1455,-1621,7.75},heading=' + Math.PI/2));
assert.equal(readScenario(dockText,[site(dock)]).spawnPoint,dock.id);
assert.throws(() => writeScenario(site({...dock,heading:NaN}),'drone',false,dock.id),/spawn point/);
assert.throws(() => writeScenario(site({...dock,positionENU:[1e50,0,0]}),'drone',false,dock.id),/spawn point/);
assert.throws(() => writeScenario(site({...dock,positionENU:[1,2]}),'drone',false,dock.id),/spawn point/);
assert.throws(() => writeScenario({...quarryWorld,environment:'City.World(); end M'},'drone',false,''),/compatible/);
assert.throws(() => writeScenario({...quarryWorld,bindings:new Map([['drone','Drone..System']])},'drone',false,''),/compatible/);
assert.deepEqual(readScenario(quarryText.replaceAll('RumocaLabScenario', 'RumocaSimScenario'), both), readScenario(quarryText, both));
assert.throws(() => readScenario(quarryText.replace('RumocaLabScenario', 'RumocaSimScenario'), both), /saved from Rumoca Lab/);
assert.match(quarryText, /redeclare model Environment = RumPakStd\.Worlds\.Quarry\.World,/);
assert.deepEqual(readScenario(quarryText, both), {world: 'quarry', system: 'drone', multiplayer: true, spawnPoint: ''});
assert.equal(readScenario(quarryText.replace('.Standalone','.System'),both).system,'drone');
const oldName=standalone.replace('.Standalone','.System');
const installed={...quarryWorld,bindings:new Map([...quarryWorld.bindings,['original',oldName]])};
assert.equal(readScenario(quarryText.replace(standalone,oldName),[installed]).system,'original');
assert.throws(() => readScenario(quarryText, worlds), /world is unavailable/);
assert.throws(() => readScenario(quarryText.replace('Rdd2', 'Hobie16'), both), /entity is unavailable in this world/);
assert.throws(() => readScenario(quarryText.replaceAll('RumocaLabScenario', 'OceanScenario'), both), /saved from Rumoca Lab/);
assert.throws(() => writeScenario(ocean, 'tram', false, ''), /compatible entity/);
assert.throws(() => writeScenario(ocean, 'drone', false, 'a b'), /spawn point/);
assert.throws(() => writeScenario(undefined, 'drone', false, ''), /Choose a world/);

console.log('Scenario worlds passed: ' + worlds.map(world => world.name + ' (' + world.bindings.size + ' systems)').join(', ') + '.');
