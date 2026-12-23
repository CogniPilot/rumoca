import assert from 'node:assert/strict';
import test from 'node:test';
import {launchAssets} from '../viewer/asset-pack-catalog.mjs';
import {streamTiles} from '../viewer/world-tile-streaming.mjs';

test('launch combines a remote world and entity while resolving each against its own manifest',async()=>{
  const launch=new URL('https://sim.test/coastal/index.html?world=pines&entity=rover');
  launch.searchParams.append('pack','https://terrain.test/pines/pack.json');
  launch.searchParams.append('pack','https://vehicles.test/rovers/pack.json');
  const files={
    'https://sim.test/coastal/pack.json':{schema:1},
    'https://terrain.test/pines/pack.json':{schema:1,worlds:[{id:'pines',map:'map.json',roads:'roads.glb'}]},
    'https://vehicles.test/rovers/pack.json':{schema:1,entities:[{id:'rover',visualization:{glb:'rover.glb',body:'Chassis',links:['Wheel']},drives:[
      {world:'pines',runtime:'pines/manifest.json',model:'RoverDrive'}
    ]}]}
  };
  const assets=await launchAssets(launch,'pack.json',url=>files[url.href]);
  assert.equal(assets.map.href,'https://terrain.test/pines/map.json');
  assert.equal(assets.runtime.href,'https://vehicles.test/rovers/pines/manifest.json');
  assert.equal(assets.model,'RoverDrive');
  assert.equal(assets.visual.url.href,'https://vehicles.test/rovers/rover.glb');
  assert.deepEqual(assets.visual.links,['Wheel']);
  launch.searchParams.set('entity','unknown');
  await assert.rejects(launchAssets(launch,'pack.json',url=>files[url.href]),/Unknown world or entity/);
});

test('LOD replacement keeps the current scene visible and releases stale loads',async()=>{
  const jobs=[],attached=new Set(),released=[];
  const stream=streamTiles([{id:'a',minX:0,maxX:192,minZ:0,maxZ:192}],{
    load:(_,level,signal)=>new Promise(resolve=>jobs.push({level,signal,resolve})),
    mount:payload=>attached.add(payload),
    release:payload=>{attached.delete(payload);released.push(payload);},
    concurrency:1
  });
  const tick=()=>new Promise(resolve=>setImmediate(resolve));
  stream.update(-400,0);
  await tick();
  assert.equal(jobs[0].level,'far');
  jobs[0].resolve('far asset');
  await tick();
  stream.update(0,0);
  await tick();
  assert.equal(jobs[1].level,'near');
  assert.deepEqual([...attached],['far asset']);
  jobs[1].resolve('near asset');
  await tick();
  assert.deepEqual([...attached],['near asset']);
  stream.update(-450,0);
  await tick();
  stream.update(-900,0);
  assert.equal(jobs[2].signal.aborted,true);
  jobs[2].resolve('late asset');
  await tick();
  assert.deepEqual([...attached],[]);
  assert.deepEqual(released,['far asset','near asset','late asset']);
  assert.deepEqual(stream.stats(),{near:0,far:0,loading:0});
});

test('the explorer offers compatible runtimes from the built-in and configured packs',async t=>{
  const {spawnChoices}=await import('../viewer/spawned-models.mjs');
  const local='https://sim.test/spawn-pack.json', remote='https://packs.test/cars/pack.json';
  const drive=(world,runtime)=>({world,runtime,model:'Drive',spawn:{origin:[0,0,0],spacing:[6,0]}});
  const entity=(id,drives)=>({id,metadata:'model.json',drives});
  const packs={
    [local]:{schema:1,id:'std',entities:[entity('defender',[drive('city','runtime/manifest.json')]),
      entity('boat',[{...drive('city','boat.json'),notice:'Sailing dynamics are inactive.'}])]},
    [remote]:{schema:1,id:'roads',entities:[entity('delivery',[drive('city','delivery.json')]),
      entity('other-world',[drive('empty','empty.json')])]},
  };
  t.mock.method(globalThis,'fetch',async url=>packs[url.href] ? Response.json(packs[url.href]) : new Response(null,{status:404}));
  const launch=new URL('https://sim.test/');
  launch.searchParams.append('pack',remote);
  launch.searchParams.append('pack','https://packs.test/unavailable.json');
  const choices=await spawnChoices('city',new URL(local),launch.href);
  assert.deepEqual(choices.map(({name,pack,runtime})=>[name,pack,runtime.href]),[
    ['defender','std','https://sim.test/runtime/manifest.json'],
    ['boat','std','https://sim.test/boat.json'],
    ['delivery','roads','https://packs.test/cars/delivery.json'],
  ]);
  assert.equal(choices.find(choice=>choice.name==='boat').notice,'Sailing dynamics are inactive.');
});

test('driving lookahead requests upcoming tiles after the visible area', async () => {
  const requested = [];
  const stream = streamTiles([
    {id: 'behind', minX: -830, maxX: -760, minZ: 0, maxZ: 100},
    {id: 'upcoming', minX: 760, maxX: 830, minZ: 0, maxZ: 100},
    {id: 'approach', minX: 310, maxX: 410, minZ: 0, maxZ: 100},
    {id: 'current', minX: 0, maxX: 100, minZ: 0, maxZ: 100},
  ], {
    load: async (tile, level) => requested.push([tile.id, level]),
    mount: () => {},
    release: () => {},
    concurrency: 1,
  });
  const settle = () => new Promise(resolve => setImmediate(resolve));
  for (let cycle = 0; cycle < 3; cycle++) {
    stream.update(0, 0, 0, 0, {x: 180, z: 0});
    await settle();
  }
  assert.deepEqual(requested, [['current', 'near'], ['approach', 'near'], ['upcoming', 'far']]);
  stream.update(0, 0);
  await settle();
  assert.deepEqual(stream.stats(), {near: 1, far: 1, loading: 0});
  stream.close();
});
