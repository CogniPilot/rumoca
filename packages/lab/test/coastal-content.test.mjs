import assert from 'node:assert/strict';
import test from 'node:test';
import {fileURLToPath,pathToFileURL} from 'node:url';
import {mkdtemp,readFile,rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {stageCityViewer} from '../stage-actor-preview.mjs';
import {drivingMetadata,modelMetadata,visualFiles} from '../../../infra/modelica_models/model-metadata.mjs';
import {controlGain, driverControls, keyboardAxisKey, keyboardSticks, pilotSticks} from '../viewer/keyboard-sticks.mjs';
import {launchAssets} from '../viewer/asset-pack-catalog.mjs';
import {groundTrack, launchTiles, streamTiles} from '../viewer/world-tile-streaming.mjs';
import {districtRuntime} from '../viewer/district-runtime.mjs';
import {districtObstacles, mountActivity, mountDistricts} from '../viewer/worlds/city/districts.mjs';
import {modelLoader} from '../viewer/library-model.mjs';
import {cameraPlacement, tileProfile} from '../viewer/generated/scene-projections.mjs';
import {ShoreIndex,ShoreLine,Section,Resolution,DropSeed,programs} from '../viewer/generated/coastal-view.mjs';
import {sceneKit} from '../viewer/frames.mjs';

test('a ground spawn includes both sides of a seam, the road and the room only once', () => {
  const box = {minX:-100, maxX:0, minZ:-100, maxZ:-10, minY:140, maxY:150};
  const tiles = [
    {...box, id:'west', interior:'room'},
    {...box, id:'east', minX:0, maxX:100},
    {...box, id:'road', minX:-20, maxX:20},
    {...box, id:'building', recipe:'district.json.gz'},
    {...box, id:'remote', maxX:-50},
  ];
  const map = {tiles, streaming:{initialGround:true}};
  const launch = up => launchTiles(map, [0.001, 50, up], true);
  const initial = launch(151).map(({tile,level})=>({tile,level,payload:tile.id+'/'+level}));
  assert.deepEqual(initial.map(x=>x.payload), ['west/near','west/interior','east/near','road/near']);
  assert.deepEqual(launch(350).map(x=>x.tile.id), ['west','east','road']);
  assert.deepEqual(launchTiles({tiles}, [0,50,151], true), []);
  assert.equal(launchTiles({tiles}, [0,50,151], false).length, 4);
  assert.deepEqual(launchTiles(map, [-3100,50,151], true), []);
  const released = [];
  const stream = streamTiles(tiles.slice(0,3), {initial, load:assert.fail, mount:assert.fail,
    release:payload=>released.push(payload)});
  stream.update(0.001,-50);
  assert.deepEqual(stream.stats(), {near:3, far:0, interior:1, loading:0});
  stream.close();
  assert.deepEqual(released.sort(), initial.map(x=>x.payload).sort());
});

test('coastal sections cover whole tiles across the origin and reproduce the spray sequence',async()=>{
  const {SurfMesh,SurfExtent}=await import('../authoring/generated/coastal.mjs');
  const extent=SurfExtent({firstRow:-2,lastRow:1,size:100,length_m:96,dropsPerMetre:SurfMesh.dropsPerMetre});
  assert.deepEqual(extent,{south:-192,north:288,drops:864});
  assert.deepEqual(SurfMesh.water.map((_,i)=>[SurfMesh.wash[i].length,SurfMesh.curl[i].length]),
    [[2,2],[2,2],[2,2]]);
  const drop=DropSeed({first:extent.south,index:0,count:extent.drops,length_m:96,state:SurfMesh.seed});
  assert.deepEqual(drop,{north:-192,phase:.45624108985066414,seed:.9361516495700926,nextState:4020740719});
});

test('the last survey station always has two legal neighbours for interpolation',()=>{
  const sample=north=>ShoreIndex({north,south:-10,spacing:2,last:3});
  assert.deepEqual(sample(-11),{lower:0,fraction:0});
  assert.deepEqual(sample(-4),{lower:2,fraction:1});
  assert.deepEqual(sample(0),sample(-4));
  const {fraction}=sample(-5.5);
  assert.deepEqual(ShoreLine({firstEast:8,secondEast:16,fraction,tide:1,beachSlope:.5}),{east:8});
});

test('shore detail preserves foam and spray through the separate exit thresholds',()=>{
  const path=fileURLToPath(new URL('../viewer/generated/',import.meta.url));
  const display=modelMetadata(path,'coastal.json');
  const {nearRange,nearExit,middleRange,middleExit,farRange:horizon}=display;
  const section=north=>Section({north,first:0,length_m:96,horizon});
  assert.deepEqual(section(-horizon),{station:0,visible:1});
  assert.deepEqual(section(97+horizon),{station:96,visible:0});
  const level=(east,previous)=>Resolution({...display,east,previous,north:0,station:0,up:0,shore:0,tide:0});
  assert.deepEqual(level(nearRange,2),{tier:2,foam:1,spray:1});
  assert.deepEqual(level(nearExit,2),level(nearRange,1));
  assert.deepEqual(level(middleRange,1),{tier:1,foam:1,spray:0});
  assert.deepEqual(level(middleExit,1),{tier:0,foam:0,spray:0});
});

test('only the curling wave reads the motion texture',()=>{
  assert.deepEqual(Object.keys(programs).sort(),['breaker','ground','sky','spray','wash','water']);
  for(const [name,{vertexShader,fragmentShader}] of Object.entries(programs)){
    assert.equal(vertexShader.includes('uniform sampler2D breakerMotion;'),name==='breaker',name);
    assert.ok(!fragmentShader.includes('breakerMotion'),name);
  }
});

test('near and far palms keep the same root and crown across tile swaps',async()=>{
  const {palmGeometry}=await import('../authoring/Worlds/CoastalDrive/palms.mjs');
  const tree={x:119,y:1.25,z:-760,height:7,variant:.6};
  let crown;
  for(const near of [false,true]){
    const meshes=[];
    const batch={surface(points,colors,indices){
      assert.equal(colors.length,points.length);
      assert.ok(points.every(row=>row.every(Number.isFinite)));
      assert.ok(colors.every(row=>row.every(Number.isFinite)));
      assert.ok(indices.every(i=>Number.isInteger(i)&&i>=0&&i<points.length));
      meshes.push(points);
    }};
    palmGeometry(batch,batch,tree,near);
    const [trunk,first]=meshes;
    assert.equal(meshes.length,near?33:11);
    assert.equal(trunk.length,near?360:56);
    assert.equal(trunk[0][1],tree.y-.08);
    assert.equal(first.length,near?26:12);
    const center=first[0].map((x,i)=>(x+first[1][i])/2);
    assert.equal(center[1],trunk.at(-1)[1]);
    if(crown)assert.ok(center.every((x,i)=>Math.abs(x-crown[i])<1e-12));
    crown=center;
  }
});

test('the coastal planting lattice, road clearance and fine edge samples use global metres',async()=>{
  const {Parcel,Plots,Clearance,SurfaceTile,Boundary}=await import('../authoring/generated/coastal.mjs');
  const {x0,z0}=Plots({minX:-96,minZ:-96});
  assert.deepEqual([x0,z0],[-85,-95]);
  const cell={x:119,z:-760};
  assert.equal(Parcel({...cell,shore:150}).palm,0);
  assert.equal(Parcel({...cell,shore:149}).palm,1);
  assert.equal(Parcel({...cell,shore:130}).palm,0);
  assert.equal(Clearance({...cell,px:107,pz:-760}).clear,0);
  assert.equal(Clearance({...cell,px:106,pz:-760}).clear,1);
  const edge=SurfaceTile({minX:-96,minZ:-96,size:192,near:1,row:0,column:1});
  assert.equal(edge.edge,1);
  assert.deepEqual([edge.first,edge.run,edge.last],[-96,-88,-72]);
  assert.equal(Boundary({...edge,a:3,b:9}).value,5);
});

test('coastal road ribbons follow the authored centripetal route through every bend',async()=>{
  const {RoadFrame,RoadKnot,RoadPoint,RoadChord,RoadPlan,RoadStrip}=await import('../authoring/generated/coastal.mjs');
  const {CatmullRomCurve3,Vector3}=await import('../viewer/vendor/three.module.mjs');
  const {default:{routes}}=await import('../../../modelica/packs/RumPakStd/Worlds/CoastalDrive/routes.json',{with:{type:'json'}});
  for(const {points} of routes){
    const curve=new CatmullRomCurve3(points.map(([x,z])=>new Vector3(x,0,z)),false,'centripetal');
    const sample=t=>{
      const k=RoadKnot({t,count:points.length});
      const [ax,az]=points[k.first],[bx,bz,leftWidth]=points[k.left];
      const [cx,cz,rightWidth]=points[k.right],[dx,dz]=points[k.last];
      return RoadPoint({...k,ax,az,bx,bz,cx,cz,dx,dz,leftWidth,rightWidth});
    };
    const {count,dashStride}=RoadPlan({length:curve.getLength()});
    assert.equal(dashStride,4);
    for(let index=0;index<=count;index++){
      const {t,beforeT,afterT}=RoadFrame({index,count});
      const p=sample(t),a=sample(beforeT),b=sample(afterT);
      const {dx,dz}=RoadChord({x:a.x,z:a.z,ex:b.x,ez:b.z});
      const expected=curve.getPoint(t),tangent=curve.getTangent(t);
      assert.ok(Math.hypot(p.x-expected.x,p.z-expected.z)<1e-10);
      assert.ok(Math.hypot(dx-tangent.x,dz-tangent.z)<1e-10);
      const ribbon=RoadStrip({...p,dx,dz,band:1,side:0});
      assert.ok(Math.abs(Math.hypot(ribbon.ax-ribbon.bx,ribbon.az-ribbon.bz)-2*p.width)<1e-10);
    }
  }
});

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

test('street activity animates independent dressed Actor skeletons at the simulation clock and solar elevation',async t=>{
  const dir=fileURLToPath(new URL('../../../modelica/packs/RumPakStd/Entities/Actor/',import.meta.url));
  const source=join(dir,'Resources/Visualization/Momentum/Person.glb');
  assert.ok(visualFiles(join(dir,'Resources/Visualization'),modelMetadata(dir)).includes('Momentum/Person.glb'));
  // Node has no browser image decoder. Keep the real GLB, texture references, rig and materials.
  const saved=new Map(['self','createImageBitmap'].map(name=>[name,globalThis[name]]));
  t.after(()=>{for(const [name,value] of saved)if(value===undefined)delete globalThis[name];else globalThis[name]=value;});
  globalThis.self=globalThis;
  globalThis.createImageBitmap=async blob=>({size:blob.size,width:1,height:1});
  const {scene:person}=await modelLoader().parseAsync(new Uint8Array(await readFile(source)).buffer,'');
  const route={speed:1,offset:0,threshold:.5,activity:[0,1],points:[[0,0,2,0],[10,0,3,10],[0,0,2,20]]};
  const scene=new sceneKit.Group(), dispose=new AbortController();
  const update=mountActivity(scene,[{...route,id:1,walk:true},{...route,id:2,walk:false},{...route,id:3,walk:true,offset:.65}],
    person,new sceneKit.Group(),dispose.signal);
  const eye={x:0,y:2,z:0};
  update(eye,.25,-1);
  assert.equal(scene.getObjectByName('Route 1'),undefined);
  update(eye,.25,1);
  const walker=scene.getObjectByName('Route 1'),car=scene.getObjectByName('Route 2');
  assert.ok(Math.abs(walker.position.x-.25609375)<1e-7);
  assert.ok(Math.abs(car.position.y-2.025609375)<1e-7);
  assert.equal(car.quaternion.y<0,true);
  const body=walker.getObjectByName('Body'),other=scene.getObjectByName('Route 3');
  const left=walker.getObjectByName('l_upleg'),right=walker.getObjectByName('r_upleg');
  assert.ok(body.isSkinnedMesh && body.skeleton.bones.includes(left));
  assert.notEqual(body.skeleton,other.getObjectByName('Body').skeleton);
  assert.ok(body.geometry.attributes.normal && body.material.map.image.size>0);
  assert.ok(body.geometry.index.count < person.getObjectByName('Body').geometry.index.count);
  const shirts=['clothing_tshirt','clothing_hoodie'].map(name=>walker.getObjectByName(name)).filter(m=>m.visible);
  assert.equal(shirts.length,1);
  assert.equal(shirts[0].skeleton,body.skeleton);
  assert.ok(left.quaternion.x*right.quaternion.x<0 && other.getObjectByName('l_upleg').quaternion.x>.1);
  assert.ok(walker.getObjectByName('r_lowleg').quaternion.x>walker.getObjectByName('l_lowleg').quaternion.x);
  assert.notEqual(walker.scale.y,other.scale.y);
  assert.notEqual(walker.getObjectByName('clothing_jeans').material.color.getHex(),
    other.getObjectByName('clothing_jeans').material.color.getHex());
  assert.ok(new sceneKit.Vector3(0,0,1).applyQuaternion(walker.quaternion).x>.99);
  const initial=left.quaternion.x;
  update(eye,.25,1);
  assert.equal(left.quaternion.x,initial);
  update(eye,12,1);
  assert.notEqual(left.quaternion.x,initial);
  assert.ok(Math.abs(walker.position.x-9.28)<1e-7);
  assert.ok(car.quaternion.y>0);
  update(eye,20.25,1);
  assert.ok(Math.abs(walker.position.x-.25609375)<1e-7);
  update({...eye,x:350},20.25,1);
  assert.ok(!walker.visible && car.visible);
  update(eye,20.25,-1);
  assert.ok(!walker.visible && !car.visible);
  dispose.abort();
  assert.equal(scene.children.length,0);
});

test('traffic changes detail and lights while the wheels follow measured travel',()=>{
  const scene=new sceneKit.Group(), fleet=new sceneKit.Group(), dispose=new AbortController();
  for(const level of [0,1,2]){
    const car=new sceneKit.Group(), wheel=new sceneKit.Group();
    car.name='Car0'+level;
    wheel.name='Wheel0'+level+'0';
    car.add(wheel);
    for(const name of ['Running lights','Tail lights']){
      car.add(new sceneKit.Mesh(undefined,new sceneKit.MeshStandardMaterial({name})));
    }
    fleet.add(car);
  }
  const route={id:2,walk:false,speed:1,offset:0,activity:[1,1],threshold:.5,
    points:[[0,0,2,0],[5,0,2,10],[5,0,2,15]],wheelTravel:[0,5,5]};
  const update=mountActivity(scene,[route],null,fleet,dispose.signal);
  const at=(x,time,sunUp)=>{
    update({x,y:2,z:0},time,sunUp);
    const root=scene.getObjectByName('Route 2');
    assert.equal(root.children.length,1);
    return root.children[0];
  };
  const near=at(0,10,1), angle=near.children[0].rotation.x;
  assert.equal(near.name,'Car00');
  assert.ok(angle<0);
  assert.equal(near.children[1].material.emissiveIntensity,0);
  const mid=at(85,11,.06);
  assert.equal(mid.name,'Car01');
  assert.equal(mid.children[0].rotation.x,angle);
  assert.equal(mid.children[1].material.emissiveIntensity,.5);
  const far=at(220,14,-1);
  assert.equal(far.name,'Car02');
  assert.equal(far.children[0].rotation.x,angle);
  assert.equal(far.children[2].material.emissiveIntensity,1);
  assert.equal(Math.abs(at(0,0,1).children[0].rotation.x),0);
  dispose.abort();
});

function districtWorkers(t) {
  const original = globalThis.Worker, workers = [], lifetime = new AbortController();
  t.after(() => {
    lifetime.abort();
    if (original === undefined) delete globalThis.Worker;
    else globalThis.Worker = original;
  });
  globalThis.Worker = class {
    sent = [];
    constructor(url, options) {
      assert.equal(url.href, new URL('../viewer/district-builder.mjs', import.meta.url).href);
      assert.equal(options.type, 'module');
      workers.push(this);
    }
    postMessage(message) { this.sent.push(message); }
    terminate() { this.closed = true; }
    reply(id, mesh) { this.onmessage({data:{id,mesh}}); }
  };
  const build = districtRuntime(file => new URL(file,'https://fixture.invalid/'), 'weights.json', lifetime.signal);
  return {build, workers, lifetime};
}

test('lawn generation uses the vegetation response instead of fetching a second page', async t => {
  const {build, workers, lifetime} = districtWorkers(t);
  const bytes = new TextEncoder().encode(JSON.stringify({side:4,lawn:[[0,1,3]]}));
  const pending = build(bytes, 'lawn', lifetime.signal);
  const [worker] = workers, [request] = worker.sent;
  assert.equal(request.recipe, bytes);
  assert.equal(request.digest, undefined);
  worker.reply(request.id, new Uint8Array(0));
  assert.equal((await pending).byteLength, 0);
});

test('district worker cancels one recipe independently and drains remaining work on shutdown', async t => {
  const {build, workers, lifetime} = districtWorkers(t);
  const a = new AbortController(), b = new AbortController();
  const first = build('a.json.gz','far',a.signal), second = build('b.json.gz','near',b.signal);
  const [worker] = workers, [far, near] = worker.sent;
  assert.deepEqual([workers.length, far.near, near.near], [1,false,true]);
  assert.equal(near.source.weights, 'https://fixture.invalid/weights.json');
  a.abort();
  await assert.rejects(first,{name:'AbortError'});
  assert.deepEqual(worker.sent[2], {id:far.id,cancel:true});
  worker.reply(far.id, new Uint8Array([1]));
  const mesh = new Uint8Array([2]);
  worker.reply(near.id, mesh);
  assert.equal(await second, mesh.buffer);
  const last = build('c.json.gz','far',b.signal);
  lifetime.abort();
  await assert.rejects(last,{name:'AbortError'});
  assert.ok(worker.closed);
  assert.throws(() => build('d.json.gz','near',b.signal),{name:'AbortError'});
});

test('district worker restart ignores old errors and cleans up failed sends', async t => {
  const {build, workers} = districtWorkers(t);
  const job = signal => build('tile.json.gz','near',signal);
  const a = new AbortController(), first = job(a.signal);
  workers[0].onerror({message:'crash'});
  await assert.rejects(first,/crash/);
  const retry = job(a.signal), fresh = workers[1];
  workers[0].onerror({message:'late error'});
  fresh.reply(fresh.sent[0].id, new Uint8Array([1]));
  assert.equal((await retry).byteLength, 1);
  assert.ok(!fresh.closed);
  const b = new AbortController();
  t.mock.method(fresh, 'postMessage', () => { throw Error('send failed'); }, {times:1});
  await assert.rejects(job(b.signal),/send failed/);
  b.abort();
  assert.equal(fresh.sent.length,1);
  const pending = job(a.signal);
  fresh.onmessageerror({});
  await assert.rejects(pending,/message/i);
});

test('turning the camera gives the visible district the pending worker slot', async t => {
  const {build, workers} = districtWorkers(t);
  const tiles = ['a','b'].map(id => ({id,minX:0,maxX:12,minZ:0,maxZ:12}));
  const mounted = [];
  const stream = streamTiles(tiles,{
    concurrency:1,
    load:(tile,level,signal) => build(tile.id,level,signal),
    mount:mesh => mounted.push(mesh),
    release() {},
  });
  const face = async id => {
    stream.update(0,0,0,0,undefined,{visible:tile => tile.id === id});
    await new Promise(resolve => setImmediate(resolve));
  };
  await face('a');
  await face('b');
  const [worker] = workers, [a, cancel, b] = worker.sent;
  assert.deepEqual(cancel, {id:a.id,cancel:true});
  assert.equal(b.recipe,'https://fixture.invalid/b');
  const mesh = new Uint8Array([2]);
  worker.reply(a.id, new Uint8Array([1]));
  worker.reply(b.id, mesh);
  await face('b');
  assert.deepEqual(mounted,[mesh.buffer]);
  stream.close();
});

test('tile cancellation immediately frees a single slot even during uncancellable decoding', async () => {
  const jobs = [], released = [], mounted = [];
  const stream = streamTiles([{id:'a',minX:0,maxX:12,minZ:0,maxZ:12}],{
    concurrency:1,
    load:(_,level,signal) => new Promise(resolve => jobs.push({level,signal,resolve})),
    mount:payload => mounted.push(payload),
    release:payload => released.push(payload),
  });
  const tick = () => new Promise(resolve => setImmediate(resolve));
  stream.update(-400,0);
  await tick();
  stream.update(0,0);
  await tick();
  assert.equal(jobs[0].signal.aborted,true);
  assert.deepEqual(jobs.map(j => j.level), ['far','near']);
  jobs[0].resolve('late far');
  await tick();
  assert.equal(stream.stats().loading,1);
  jobs[1].resolve('near');
  await tick();
  stream.update(-400,0);
  stream.close();
  await tick();
  assert.equal(jobs.length,2);
  assert.deepEqual(mounted,['near']);
  assert.deepEqual(released,['late far','near']);
  assert.deepEqual(stream.stats(),{near:0,far:0,loading:0});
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

test('district detail and retirement use distinct entry and exit ranges', async () => {
  const levels = [], released = [];
  const stream = streamTiles([{id:'tile', minX:0, maxX:50, minZ:-50, maxZ:0}], {
    near:520, far:4500,
    load:async (_, level) => level,
    mount:level => levels.push(level),
    release:level => released.push(level),
  });
  const update = async (distance, altitude=0, visible=true) => {
    const high = !!tileProfile(520,4500,altitude,120).high;
    stream.update(-distance, 0, -distance, 0, undefined, {high, visible:() => visible});
    await new Promise(resolve => setImmediate(resolve));
  };
  await update(520, 120, false);
  assert.deepEqual(levels, []);
  await update(520, 120);
  await update(587);
  assert.deepEqual(levels, ['near']);
  await update(588);
  await update(520);
  await update(520, 121);
  assert.deepEqual(levels, ['near', 'far', 'near', 'far']);
  await update(4595);
  assert.equal(stream.stats().far, 1);
  await update(4596);
  assert.deepEqual(released, levels);
  assert.equal(stream.stats().far, 0);
});

test('unstarted shells have no detail or visibility hysteresis', async () => {
  const tile = (id, minX) => ({id, minX, maxX:minX+10, minZ:0, maxZ:10});
  const requests = [];
  const stream = streamTiles([tile('current',0), tile('queued',190), tile('culled',620)], {
    concurrency:1,
    load:async ({id},level) => requests.push([id,level]),
    mount() {}, release() {},
  });
  const tick = () => new Promise(resolve => setImmediate(resolve));
  stream.update(0,0,0,0,undefined,{visible:tile => tile.id !== 'culled'});
  await tick();
  assert.deepEqual(requests, [['current','near']]);
  for (let i=0; i<2; i++) {
    stream.update(-50,0);
    await tick();
  }
  assert.deepEqual(requests, [['current','near'],['queued','far']]);
  stream.close();
});

test('cancelled upgrades fall back to the resident shell for detail hysteresis', async () => {
  const tile = {id:'tile', minX:0, maxX:10, minZ:0, maxZ:10};
  const jobs = [];
  const stream = streamTiles([tile], {
    initial:[{tile, level:'far', payload:'coarse'}],
    load:(_,level,signal) => new Promise(resolve => jobs.push({level,signal,resolve})),
    mount() {}, release() {},
  });
  const move = async (distance, visible=true) => {
    stream.update(-distance,0,-distance,0,undefined,{visible:()=>visible});
    await new Promise(resolve => setImmediate(resolve));
  };
  await move(190);
  await move(240);
  assert.equal(jobs[0].signal.aborted, false);
  await move(240,false);
  assert.equal(jobs[0].signal.aborted, true);
  jobs[0].resolve('late detail');
  await move(240);
  assert.deepEqual(jobs.map(job => job.level), ['near']);
  assert.deepEqual(stream.stats(), {near:0, far:1, loading:0});
  stream.close();
});

test('offscreen rooms use the entry distance until an interior request starts', async () => {
  const tile = {id:'house', minX:0, maxX:10, minZ:0, maxZ:10, interior:'rooms.glb'};
  const requests = [];
  const stream = streamTiles([tile], {
    initial:[{tile,level:'near',payload:'shell'}],
    load:async (_,level) => requests.push(level),
    mount() {}, release() {},
  });
  const move = async (distance, visible) => {
    stream.update(0,0,-distance,0,undefined,{visible:()=>visible});
    await new Promise(resolve => setImmediate(resolve));
  };
  await move(42,false);
  await move(60,true);
  assert.deepEqual(requests, []);
  await move(42,true);
  assert.deepEqual(requests, ['interior']);
  stream.close();
});

test('interiors wait for the shell and retire independently on camera departure or loss of detail', async () => {
  const tile = {id:'house', minX:0, maxX:200, minZ:-200, maxZ:0, interior:'rooms.glb'};
  const jobs=[], mounted=new Set(), released=[];
  const stream = streamTiles([tile], {
    load:(_, level, signal)=>new Promise(resolve=>jobs.push({level, signal, resolve})),
    mount:level=>mounted.add(level),
    release:level=>{ mounted.delete(level); released.push(level); },
  });
  const tick=()=>new Promise(resolve=>setImmediate(resolve));
  const move = async (distance, high=false) => {
    stream.update(0, 0, -distance, 0, undefined, {high, visible:()=>true});
    await tick();
  };
  await move(0);
  await move(0);
  assert.deepEqual(jobs.map(job=>job.level), ['near']);
  jobs[0].resolve('shell');
  await tick();
  await move(43);
  assert.equal(jobs.length, 1);
  await move(42);
  assert.equal(jobs[1].level, 'interior');
  jobs[1].resolve('rooms');
  await tick();
  await move(60);
  assert.deepEqual([...mounted], ['shell','rooms']);
  await move(61);
  assert.deepEqual([...mounted], ['shell']);
  await move(12);
  await move(12, true);
  assert.equal(jobs[2].signal.aborted, true);
  assert.equal(jobs[3].level, 'far');
  jobs[2].resolve('late rooms');
  jobs[3].resolve('coarse');
  await tick();
  assert.deepEqual([...mounted], ['coarse']);
  assert.deepEqual(released, ['rooms','late rooms','shell']);
  stream.close();
  assert.equal(mounted.size, 0);
});

test('district culling keeps distant forward scenery and switches detail above the ceiling', async t => {
  const map = {streaming:{near:520,far:4500,frustum:true,height:120},tiles:[
    {id:'near',minX:0,maxX:50,minZ:-500,maxZ:-499,near:'detail',far:'coarse'},
    {id:'remote',minX:0,maxX:50,minZ:-4300,maxZ:-4200,near:'unused',far:'remote'},
    {id:'behind',minX:0,maxX:50,minZ:499,maxZ:500,near:'culled',far:'culled'},
  ]};
  const {field,nearPlane,farPlane} = cameraPlacement(9,0,0,0,0,0,0,0);
  const camera = new sceneKit.PerspectiveCamera(field,2,nearPlane,farPlane);
  const requested = [];
  t.mock.method(globalThis,'fetch',async url => {
    requested.push(url.pathname);
    return new Response(null,{status:404});
  });
  for (const [height,level] of [[120,'/detail'],[121,'/coarse']]) {
    const lifetime = new AbortController();
    const tiles = mountDistricts(new sceneKit.Group(),map,file => new URL(file,'https://fixture.invalid/'),lifetime.signal);
    camera.position.y = height;
    tiles.update(0,0,0,0,undefined,camera);
    await new Promise(resolve => setImmediate(resolve));
    lifetime.abort();
    assert.deepEqual(requested.splice(0), [level, '/remote']);
  }
});

test('alpine cameras load measured terrain and legacy tiles at their actual elevation', async t => {
  const tile={minX:0,maxX:50,minZ:-80,maxZ:-70,near:'detail',far:'coarse'};
  const map={streaming:{frustum:true},tiles:[
    {...tile,id:'alpine',minY:2800,maxY:3290,near:'alpine'},
    {...tile,id:'legacy',near:'legacy'},
    {...tile,id:'valley',minY:160,maxY:210,near:'offscreen'},
  ]};
  const camera=new sceneKit.PerspectiveCamera(45,2,.1,5000);
  camera.position.y=2890;
  const requested=[];
  t.mock.method(globalThis,'fetch',async url=>{
    requested.push(url.pathname);
    return new Response(null,{status:404});
  });
  const lifetime=new AbortController();
  const tiles=mountDistricts(new sceneKit.Group(),map,file=>new URL(file,'https://fixture.invalid/'),lifetime.signal);
  tiles.update(0,0,0,0,undefined,camera);
  await new Promise(resolve=>setImmediate(resolve));
  lifetime.abort();
  assert.deepEqual(requested,['/alpine','/legacy']);
});

test('district failures defer the next request for twenty update ticks', async () => {
  let attempts = 0;
  const stream = streamTiles([{id:'tile', minX:0, maxX:1, minZ:0, maxZ:1}], {
    async load() {
      if (++attempts === 1) throw Error('temporary read failure');
      return 'scene';
    },
    mount() {}, release() {},
  });
  const tick = async () => {
    stream.update(0,0);
    await new Promise(resolve => setImmediate(resolve));
  };
  await tick();
  for (let i=0; i<19; i++) await tick();
  assert.equal(attempts, 1);
  await tick();
  assert.equal(attempts, 2);
  assert.equal(stream.stats().near, 1);
  stream.close();
});

test('a failed detail request keeps its own retry delay without blocking a distant shell', async () => {
  const levels = [];
  const stream = streamTiles([{id:'tile', minX:0, maxX:10, minZ:0, maxZ:10}], {
    async load(_, level) {
      levels.push(level);
      if (level === 'near') throw Error('missing detail');
      return 'shell';
    },
    mount() {}, release() {},
  });
  for (const distance of [190,240,300]) {
    stream.update(-distance,0);
    await new Promise(resolve => setImmediate(resolve));
    if (distance === 240) assert.deepEqual(levels, ['near']);
  }
  assert.deepEqual(levels, ['near','far']);
  stream.close();
});

test('district obstacles use ENU north and rank by box clearance before truncation', () => {
  const near = [5,200,0,3,4,2,0], far = [4,200,0,1,1,2,0], edge = [29,200,0,3,4,2,0];
  const map = {tiles:[
    {minX:0,maxX:50,minZ:150,maxZ:250,obstacles:[near]},
    {minX:0,maxX:50,minZ:-250,maxZ:-150,obstacles:[far, edge, near]},
  ]};
  assert.deepEqual(districtObstacles(map,0,200,4), [near,far]);
  assert.deepEqual(districtObstacles(map,0,200,1), [near]);
});

test('spawn lane keeps five metres of clearance in ENU and rejects bad coordinates',async()=>{
  const {startingPosition}=await import('../viewer/spawned-models.mjs');
  const lane={origin:[1,-2,1.3],spacing:[3,4]};
  assert.deepEqual(startingPosition(lane,[]),lane.origin);
  assert.deepEqual(startingPosition(lane,[[1,-2],[4,2]]),[7,6,1.3]);
  assert.throws(()=>startingPosition({...lane,spacing:[0,0]},[[1,-2]]),/occupied/);
  assert.throws(()=>startingPosition({...lane,spacing:[NaN,4]},[]),/invalid/);
});

test('placed obstacles use the scenery page width and clear unoccupied rows',async()=>{
  const {bindPlacedObstacles}=await import('../viewer/spawned-models.mjs');
  let names, rows;
  const session={bind_inputs(keys){ names=JSON.parse(keys); },write_bound(_,values){ rows=[...values]; }};
  const bind=dimensions=>bindPlacedObstacles(session,{variables:[{name:'placedObstacles',causality:'input',dimensions}]});
  assert.equal(bind([0,7]),undefined);
  assert.throws(()=>bind([1,6]),/Invalid collision port/);
  assert.throws(()=>bind([2,7,1]),/Invalid collision port/);
  const page=bind([2,7]);
  assert.deepEqual([names[0],names[7],names.at(-1)],['placedObstacles[1,1]','placedObstacles[2,1]','placedObstacles[2,7]']);
  const a=[1,2,3,4,5,6,0],b=[-4,-3,-2,1,2,3,1];
  page.write([a,b]);
  assert.deepEqual(rows,[...a,...b]);
  page.write([b]);
  assert.deepEqual(rows,[...b,...Array(7).fill(0)]);
  assert.throws(()=>page.write([a.slice(1)]),/placementBox/);
  assert.throws(()=>page.write([a,b,a]),/occupied/);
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

test('the tile ground track survives redraws and drops stale motion after stops and resets', () => {
  const ahead = groundTrack();
  assert.deepEqual(ahead(0,0,3), {x:0,z:0});
  assert.deepEqual(ahead(3,-4,3.25), {x:51,z:-68});
  assert.deepEqual(ahead(3,-4,3.25), {x:51,z:-68});
  assert.deepEqual(ahead(3,36,3.5), {x:3,z:236});
  assert.deepEqual(ahead(3,36,3.75), {x:3,z:36});
  assert.deepEqual(ahead(0,0,0), {x:0,z:0});
  assert.deepEqual(ahead(900,0,.25), {x:900,z:0});
  assert.deepEqual(ahead(901,0,5), {x:901,z:0});
});

test('district prefetch upgrades only the approaching shell and leaves its rooms unloaded', async t => {
  const map = {tiles:[220,-230].map((x,id)=>({
    id, minX:x, maxX:x+10, minZ:-5, maxZ:5, near:'detail'+id, far:'coarse'+id, interior:'rooms'
  }))};
  const lifetime = new AbortController();
  const requested = [];
  t.mock.method(globalThis,'fetch',async url => {
    requested.push(url.pathname);
    return new Response(null,{status:404});
  });
  const tiles = mountDistricts(new sceneKit.Group(),map,file=>new URL(file,'https://fixture.invalid/'),lifetime.signal);
  tiles.update(-5,0,-5,0,0);
  tiles.update(0,0,0,0,.25);
  await new Promise(resolve=>setImmediate(resolve));
  lifetime.abort();
  assert.deepEqual(requested.sort(), ['/coarse1','/detail0']);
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


test('the Defender controls drive published input, instrument and sound bindings',()=>{
  const root=fileURLToPath(new URL('../../../modelica/packs/RumPakStd/Entities/Defender110/',import.meta.url));
  const generated=fileURLToPath(new URL('../viewer/generated/',import.meta.url));
  const {driver,audio,spawn}=drivingMetadata(generated,modelMetadata(root));
  const held=new Set(['ArrowUp','KeyA','ShiftRight']);
  const bindings=driverControls(driver,(...codes)=>Number(codes.some(code=>held.has(code))));
  assert.deepEqual(bindings.names,spawn.driverInputs);
  assert.deepEqual([...bindings.sample()],[1,0,-1,1,0]);
  held.add('ArrowRight');
  assert.equal(bindings.sample()[2],0);
  held.clear();
  bindings.toggle('KeyR');
  held.add('KeyS');
  assert.deepEqual([...bindings.sample()],[0,1,0,0,1]);
  assert.equal(bindings.activeLabel,'Reverse (R)');
  assert.equal(bindings.format('speed',12.5),'Speed 45.0 km/h');
  assert.deepEqual(audio.find(({output})=>output==='engineRPM').curve[3],[2620,1,.55]);
  assert.deepEqual(audio.filter(source=>source.mode==='once').map(source=>source.output),
    ['engineStarts','suspensionBottomOuts']);
  const display=modelMetadata(generated,'coastal.json');
  assert.equal(display.widgets.find(widget=>widget.id==='beach-view').role,'toggle');
  assert.equal(display.landmarks.coast.label,'South Beach');
  assert.ok(display.nearRange<display.nearExit && display.nearExit<display.middleRange);
});

test('ocean control profiles map the same stick actions for keyboard and touch',()=>{
  const keys=keyboardSticks();
  const axis=(a,b)=>keys.get(a)-keys.get(b);
  assert.equal(keyboardAxisKey('KeyR','wasd','diver'),'ArrowUp');
  assert.equal(keyboardAxisKey('ArrowUp','mode2','diver'),'VestInflate');
  assert.equal(keyboardAxisKey('ArrowUp','wasd','sub'),'AimUp');
  assert.equal(keyboardAxisKey('ArrowUp','wasd','motorboat'),undefined);
  assert.equal(controlGain({fast:true,fine:true}),.25);
  keys.press('ArrowUp',100);
  keys.press('ArrowUp',101);
  keys.advance(200);
  assert.equal(pilotSticks(axis).pitch,.18);
  assert.equal(pilotSticks(axis,'gull').pitch,-.18);
  keys.release('ArrowUp',200);
  keys.advance(216);
  assert.equal(keys.get('ArrowUp'),.18*.85);
  keys.press('AimUp',216);
  assert.equal(keys.get('AimUp'),1);
  keys.release('AimUp',216);
  assert.equal(keys.get('AimUp'),0);
  keys.advance(2000);
  assert.equal(keys.active,false);
});

test('driver commands follow the selected model, including its scale and neutral position',()=>{
  const control={id:'arm',gesture:'axis',key:'KeyI',negativeKey:'KeyK',label:'Arm',gain:.4,neutral:.2};
  const profile={controls:[control],readouts:{}};
  const binding=driverControls(profile,key=>Number(key==='KeyK'));
  assert.deepEqual(binding.names,['arm']);
  assert.deepEqual([...binding.neutral],[.2]);
  assert.deepEqual([...binding.sample()],[-.2]);
  assert.equal(binding.hint,'K/I Arm');
  assert.throws(()=>driverControls({...profile,controls:[control,control]},()=>0),/distinct/);
});

async function checkWardrobe(load, T) {
  const {wardrobe: w} = await load('gui-launcher');
  const {wardrobeMeshes} = await load('momentum-visual');
  assert.equal(w.shirts.length, w.shirtLabels.length);
  assert.equal(w.hairMeshes.length, w.hairLabels.length);
  assert.equal(w.shirtColors.length, w.colorLabels.length);
  assert.equal(w.skinColors.length, w.skinLabels.length);
  const body = new T.Group();
  const parts = [...w.shirts, ...w.hairMeshes, w.skinMaterial, w.eyeMaterial, w.browMaterial];
  for (const name of parts) body.add(new T.SkinnedMesh(undefined, new T.MeshStandardMaterial({name})));
  const meshes = new Map(body.children.map(mesh => [mesh.material.name, mesh]));
  const dress = look => wardrobeMeshes(body, look).map(mesh => mesh.material.name);
  const look = [2, 2, 3, 1, 1, 1, 1, 3, 1, 5, 1, 3];
  const chosen = dress(look);
  assert.ok(chosen.includes('hair_ponytail01'));
  assert.ok(chosen.includes('clothing_hoodie'));
  assert.ok(!chosen.includes('clothing_tshirt'));
  assert.ok(!chosen.includes('Eyebrows'));
  assert.equal(meshes.get('Skin').material.color.getHex(), 0xffefdf);
  assert.equal(meshes.get('clothing_hoodie').material.color.getHex(), 0xab6074);
  assert.equal(meshes.get('hair_ponytail01').material.color.getHex(), 0xcfb580);
  assert.equal(meshes.get('Iris').material.color.getHex(), 0x789bb2);
  look[3] = 2;
  const shaved = dress(look);
  assert.ok(!shaved.some(name => name.startsWith('hair_')));
  assert.ok(shaved.includes(''), 'unrelated unnamed parts stay visible');
  assert.equal(wardrobeMeshes(body, look, true).length, body.children.length);
}

test('standalone city previews stage the window, wind and depth bindings together', async t => {
  const dir=await mkdtemp(join(tmpdir(),'rumoca-city-preview-'));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  for(const pedestrian of [false,true]){
    const out=join(dir,pedestrian?'walk':'drive');
    await stageCityViewer(out,{pedestrian});
    const load=name=>import(pathToFileURL(join(out,name+'.mjs')));
    const T=await load('vendor/three.module');
    const {sceneKit}=await load('frames');
    assert.equal(sceneKit.Mesh,T.Mesh);
    const {cityInteriors}=await load('city-interiors');
    const {cityTreeWind}=await load('city-tree-wind');
    const programs=await load('generated/city-materials');
    const scene=new T.Group(),map=new T.Texture();
    const pane=new T.Mesh(new T.PlaneGeometry(),new T.MeshStandardMaterial({map,name:'City room 2'}));
    const tree=new T.Mesh(new T.BoxGeometry(),new T.MeshStandardMaterial({name:'Leaves'}));
    tree.name='Sidewalk street tree';
    scene.add(tree,pane);
    cityInteriors(scene);
    assert.equal(pane.material.fragmentShader,programs.CityWindowFragment);
    assert.equal(pane.material.uniforms.roomMap.value,map);
    const tick=cityTreeWind(scene);
    const passes=[tree.material,tree.customDepthMaterial].map(material=>{
      const shader={...T.ShaderLib.standard,uniforms:{}};
      material.onBeforeCompile(shader);
      assert.match(shader.vertexShader,/cityTree\(/);
      return shader.uniforms;
    });
    tick(2.37);
    assert.equal(passes[0].cityWindTime.value,2.37);
    assert.equal(passes[0].cityWindTime,passes[1].cityWindTime);
    assert.equal(passes[1].cityLeafFlutter.value,1);
    if(pedestrian){
      await checkWardrobe(load, T);
      const {citySky}=await load('city-sky');
      assert.equal(citySky().material.fragmentShader,programs.CitySkyFragment);
    }
  }
});
