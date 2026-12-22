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
