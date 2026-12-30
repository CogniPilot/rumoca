import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {test} from 'node:test';
import {runInNewContext} from 'node:vm';
import * as T from '../viewer/vendor/three.module.mjs';
import {packIncidentGrid, packWaterRelease, placedWaterView} from '../viewer/modelica-wave-field.mjs';
import {earthFrame} from '../viewer/modelica-earth.mjs';
import {bindPaths} from '../viewer/scene-paths.mjs';
import {viewMaterials} from '../viewer/material-bindings.mjs';
import {cloudLayer} from '../viewer/earth-clouds.mjs';
import {airfieldLights} from '../viewer/airfield-lights.mjs';
import {marineSnow,waterParticleLighting} from '../viewer/marine-snow.mjs';
import {CloudInterval, CloudIntegrateFragmentStage, OceanMapFragmentStage, RiverFragmentStage}
  from '../viewer/generated/earth-materials.mjs';
import {createOceanCloudMap,writeOceanCloudInputs} from '../viewer/modelica-sky.mjs';
import {WaterReflectionBudget,waterReflectionTiers} from '../viewer/water-reflection-budget.mjs';

test('particle lighting supplies world-space lamp and aim points and clears missing beams',()=>{
  const rig=new T.Group(),lamp=new T.SpotLight(0xffffff,1,12,.4);
  rig.position.set(7,-3,5);
  lamp.position.set(1,2,3);
  lamp.target.position.set(2,5,8);
  rig.add(lamp,lamp.target);
  const lighting=waterParticleLighting(T),u=lighting.uniforms;
  lighting.update([null,lamp],.25);
  assert.deepEqual(u.rightPosition.value.toArray(),[8,-1,8]);
  assert.deepEqual(u.rightAim.value.toArray(),[9,2,13]);
  assert.deepEqual(u.rightBeam.value.toArray(),[.4,12]);
  assert.equal(u.leftBeam.value.y,0);
  lighting.update([lamp],.1);
  assert.equal(u.rightBeam.value.y,0);
  assert.equal(u.leftBeam.value.y,12);
  assert.equal(u.ambientLight.value,.1);
});

test('sediment follows the mean current, wraps in the eye volume and reuses probe buffers',()=>{
  const scene=new T.Scene(),eye=new T.Vector3(0,0,-.025);
  const snow=marineSnow(T,scene,true,waterParticleLighting(T));
  const cloud=scene.getObjectByName('Suspended sediment');
  const positions=cloud.geometry.attributes.position.array;
  assert.equal(positions.length,1250*3);
  const samples=[];
  const probe={
    set(name,values){
      if(name==='points')assert.equal(values.length,125*3);
    },
    get(name,out){
      assert.equal(name,'velocity');
      samples.push(out);
      for(let i=0;i<out.length;i+=3)out[i]=2;
    },
  };
  const draw=time=>snow.update(time,eye,0,2,probe,[0,0,0,0],[0,0,0]);
  draw(0);
  assert.equal(cloud.visible,false);
  assert.equal(samples.length,0);
  eye.z=-1;
  draw(0);
  assert.equal(cloud.visible,true);
  assert.equal(samples.length,10);
  positions[0]=6.49;
  draw(.2);
  assert.ok(Math.abs(positions[0]+6.21)<1e-6);
  assert.equal(samples.length,10);
  for(let i=0;i<=10;i++){
    draw(.22+i*.25);
    assert.equal(samples.length,11+i);
    assert.equal(samples.at(-1),samples[i%10]);
  }
  draw(0);
  assert.equal(samples.length,31);
  eye.x=33;
  draw(.05);
  assert.equal(samples.length,41);
  assert.ok(positions.every((x,i)=>Math.abs(x-eye.getComponent(i%3))<=6.5));
  eye.z=1;
  draw(.06);
  eye.z=-1;
  draw(.07);
  assert.equal(samples.length,51);
  assert.equal(cloud.geometry.attributes.position.array,positions);
  snow.dispose();
  assert.equal(scene.children.length,0);
});

test('desktop sediment uses the ambient flow until current measurements are valid',()=>{
  const scene=new T.Scene(),eye=new T.Vector3(0,0,-1);
  const snow=marineSnow(T,scene,false,waterParticleLighting(T));
  const position=scene.getObjectByName('Suspended sediment').geometry.attributes.position;
  assert.equal(position.count,2500);
  position.setXYZ(0,0,0,-1);
  const probe={sample(){assert.fail('invalid current inputs reached the probe');}};
  for(const time of [0,.125])snow.update(time,eye,0,1,probe,[0,NaN,0,0],[.5,-1]);
  assert.deepEqual(new T.Vector3().fromBufferAttribute(position,0).toArray(),[.0625,-.125,-1]);
  snow.dispose();
});

test('propeller bubbles emit downstream, follow current, fade and reject dry outlets',async()=>{
  const script=await readFile(new URL('../viewer/propulsion.js',import.meta.url),'utf8');
  const wake=runInNewContext(script+'\nbubbleWake',{Math:Object.assign(Object.create(Math),{random:()=>.5})});
  const scene=new T.Scene(),sub=new T.Group(),rotor=new T.Group();
  sub.add(rotor);
  sub.userData.rotors=[{center:new T.Vector3(),axis:new T.Vector3(0,0,1),rotor,handed:-1}];
  const step=wake(T,scene,sub,()=>{},waterParticleLighting(T));
  const {position,strength}=scene.getObjectByName('Propeller bubbles').geometry.attributes;
  const alive=()=>strength.array.filter(x=>x>0).length;
  let probes=0;
  const draw=(dt,rpm,cavitation=0)=>step(dt,[rpm],[cavitation],[.5,-.25,.1],500,()=>{probes++;return 0;});
  sub.position.z=-3;
  draw(.05,1000);
  assert.equal(alive(),0);
  draw(.05,1000);
  assert.equal(alive(),1);
  assert.equal(probes,0);
  const first=new T.Vector3().fromBufferAttribute(position,0);
  assert.ok(first.distanceTo(new T.Vector3(-.03,0,-3.0275))<1e-6);
  draw(.2,0);
  assert.ok(new T.Vector3().fromBufferAttribute(position,0).distanceTo(new T.Vector3(.07,-.05,-3.1015))<1e-6);
  assert.ok(Math.abs(strength.getX(0)-.65)<1e-6);
  draw(1,0);
  assert.equal(alive(),0);
  sub.position.z=.1;
  draw(.1,1000,1);
  assert.equal(alive(),0);
  sub.position.z=-.01;
  draw(.1,-1000);
  assert.equal(alive(),0);
  draw(.1,1000);
  assert.equal(probes,3);
  assert.equal(alive(),5);
  assert.equal(position.count,800);
  sub.position.z=-3;
  draw(10,1000,1);
  assert.equal(alive(),position.count);
  assert.equal(probes,3);
});

test('reflection tiers honor the capture preset when a fleet enters or leaves',()=>{
  assert.deepEqual(waterReflectionTiers,[
    {label:'Full',captures:true,compact:false,refraction:true,scale:1},
    {label:'Compact',captures:true,compact:true,refraction:true,scale:.75},
    {label:'Reflection only',captures:true,compact:true,refraction:false,scale:.75},
    {label:'Sky only',captures:false,compact:false,refraction:false,scale:1},
  ]);
  const budget=new WaterReflectionBudget(20);
  budget.configure(false,{refraction:true});
  assert.equal(budget.fleet(true),'crowded fleet');
  assert.equal(budget.level,1);
  assert.equal(budget.fleet(false),undefined);
  assert.equal(budget.level,1);
  budget.configure(true,{refraction:false});
  assert.equal(budget.level,2);
  assert.equal(budget.fleet(true),undefined);
  budget.configure(true,{skipCaptures:true,refraction:true});
  assert.equal(budget.level,3);
});

test('recovery requires four complete windows after physics lag, rewind or pause',()=>{
  const budget=new WaterReflectionBudget(20);
  budget.configure(true,{refraction:true});
  let endMs=0,time=0;
  function run(frames,advance=.02,track=true){
    const changes=[];
    for(let i=0;i<frames;i++){
      endMs+=20;
      time+=advance;
      const reason=budget.sample({endMs,gapMs:20,previousDrawMs:10,time},track);
      if(reason)changes.push(reason);
    }
    return changes;
  }
  assert.deepEqual(run(201,.018),[]);
  assert.deepEqual(run(150),[]);
  time=0;
  assert.deepEqual(run(151),[]);
  budget.pause();
  assert.deepEqual(run(151),[]);
  assert.deepEqual(run(200,0,false),[]);
  assert.deepEqual(run(1,0,false),['steady headroom']);
  assert.equal(budget.level,0);
});

test('three draw overruns lower the capture tier even when all frames are on time',()=>{
  const budget=new WaterReflectionBudget(20);
  const sample=(frame,draw)=>budget.sample({endMs:20*frame,gapMs:20,previousDrawMs:draw,time:frame/50},true);
  sample(0,0);
  for(let i=1;i<=99;i++)assert.equal(sample(i,i<=2||i===51||i===52?21:20),undefined);
  assert.equal(sample(100,21),'frame deadlines');
  assert.equal(budget.level,1);
});

test('sky and river stages keep the atmosphere interval when ocean maps are built',()=>{
  const interval=CloudInterval.trim();
  assert.ok(interval.length>0);
  assert.ok(CloudIntegrateFragmentStage.includes(interval));
  assert.ok(RiverFragmentStage.includes(interval));
  assert.ok(!OceanMapFragmentStage.includes(interval));
});

test('ocean cloud map reuse follows the projected drift, lighting and vapor source', async t=>{
  const original=globalThis.GPUTextureUsage;
  globalThis.GPUTextureUsage={TEXTURE_BINDING:1,RENDER_ATTACHMENT:2};
  t.after(()=>{if(original)globalThis.GPUTextureUsage=original;else delete globalThis.GPUTextureUsage;});
  let draws=0, groups=0;
  const device={
    createTexture:()=>({createView:()=>({})}), createSampler:()=>({}),
    createShaderModule:({code})=>{assert.match(code,/fn earthCloudTransfer\(/);return {};},
    createRenderPipelineAsync:async()=>({getBindGroupLayout:()=>({})}),
    createBindGroup:()=>++groups,
  };
  const encoder={beginRenderPass:()=>({setPipeline(){},setBindGroup(){},draw(){draws++;},end(){}})};
  const map=await createOceanCloudMap(device,{}), vapor={}, frame=new Float32Array(148);
  writeOceanCloudInputs(frame);
  map.draw(encoder,vapor,frame);
  assert.equal(draws,0);
  const clouds={travel:{x:1,y:-1.1},storm:false,detail:2};
  writeOceanCloudInputs(frame,clouds);
  assert.deepEqual([...frame.slice(104,108)],[2,-2,0,2]);
  map.draw(encoder,vapor,frame);
  clouds.travel.x=2.9;
  writeOceanCloudInputs(frame,clouds);
  map.draw(encoder,vapor,frame);
  assert.equal(draws,1);
  clouds.travel.x=3;
  writeOceanCloudInputs(frame,clouds);
  map.draw(encoder,vapor,frame);
  frame[144]=.3;
  map.draw(encoder,vapor,frame);
  map.draw(encoder,{},frame);
  assert.equal(draws,4);
  assert.equal(groups,2);
});

test('ground lamp records outlive a renderer switch and project once fetched', async t => {
  const life=new AbortController(), early=new AbortController(), late=new AbortController();
  const bytes=new Uint8Array(20);
  new DataView(bytes.buffer).setFloat32(0,14.5,true);
  const fetch=t.mock.method(globalThis,'fetch',async()=>new Response(bytes));
  const {promise,resolve}=Promise.withResolvers();
  const scene={userData:{}}, first=new T.Scene(), second=new T.Scene();
  const lamps=airfieldLights(scene,{groundLights:'sample'},life.signal,resolve,{});
  scene.userData.webGLView(T,first,early.signal);
  early.abort();
  await promise;
  assert.equal(scene.userData.groundLights.length,20);
  lamps.update(8,{sun:{z:-1},visibility:5500},2);
  scene.userData.webGLView(T,second,late.signal);
  await new Promise(setImmediate);
  assert.equal(fetch.mock.callCount(),1);
  assert.equal(first.children.length,0);
  const [lights]=second.children;
  assert.equal(lights.geometry.attributes.position.getX(0),14.5);
  assert.equal(lights.material.uniforms.seconds.value,8);
  lamps.update(9,{sun:{z:-1},visibility:5500},2);
  assert.equal(lights.material.uniforms.seconds.value,9);
  late.abort();
  assert.equal(second.children.length,0);
  life.abort();
  assert.deepEqual(scene.userData,{});
});

test('surveyed channels share ocean reflections while retaining their banks and downstream drift', () => {
  const life=new AbortController(),scene=new T.Scene();
  const water=viewMaterials(T,scene,0,life.signal);
  const sheet=name=>new T.Mesh(new T.PlaneGeometry(),new T.MeshStandardMaterial({name}));
  const sea=sheet('Water'),channel=sheet('Reach'),bridge=sheet('Crossing');
  const flow=[-.4,-.8,-.0003,.96];
  channel.material.userData.waterFlow=flow;
  scene.add(sea,channel,bridge);
  water.apply(scene);
  const grid=new Float32Array(1030);
  grid.set([4,2]);
  water.setSurface(grid,12);
  assert.equal(water.needsSkyMap,true);
  assert.equal(channel.material.isShaderMaterial,true);
  assert.equal(channel.material.fragmentShader,sea.material.fragmentShader);
  assert.equal(channel.material.vertexShader,sea.material.vertexShader);
  assert.equal(bridge.material.isMeshStandardMaterial,true);
  const {uniforms}=channel.material;
  assert.deepEqual(uniforms.waterFlow.value.toArray(),flow);
  assert.deepEqual(sea.material.uniforms.waterFlow.value.toArray(),[0,0,0,0]);
  assert.equal(uniforms.viewTime.value,12);
  assert.equal(uniforms.tide.value.y,0);
  assert.equal(sea.material.uniforms.tide.value.y,2);
  life.abort();
});

test('water writes its depth before the cloud pass composites an aerial view', t => {
  const life=new AbortController(),scene=new T.Scene(),uniforms={};
  t.after(()=>life.abort());
  cloudLayer(scene,{},uniforms,life.signal);
  const layer=scene.children.find(mesh=>mesh.material.uniforms===uniforms);
  const surface=viewMaterials(T,scene,0,life.signal);
  const sheets=['River surface','Water','Reach'].map(name=>
    new T.Mesh(new T.PlaneGeometry(),new T.MeshStandardMaterial({name})));
  sheets[2].material.userData.waterFlow=[.1,.2,0,.95];
  const tile=new T.Group();
  tile.add(...sheets);
  scene.add(tile);
  surface.apply(tile,true);
  assert.equal(layer.material.transparent,true);
  assert.equal(layer.material.depthWrite,false);
  for(const sheet of sheets){
    assert.equal(sheet.material.transparent,true);
    assert.equal(sheet.material.depthWrite,true);
    assert.ok(sheet.renderOrder<layer.renderOrder,sheet.userData.surveyMaterialName);
  }
});

test('renderer-independent water survives enabling Three after the first committed release', () => {
  const life = new AbortController(), three = new AbortController();
  const kit = {Vector2:T.Vector2,Vector3:T.Vector3,Vector4:T.Vector4,Color:T.Color};
  const scene = {userData:{},add(){throw Error('WebGL object on a native scene');}};
  const materials = viewMaterials(kit,scene,0,life.signal);
  const plain = {isMesh:true,material:{name:'Water',visible:true}};
  const native = {traverse:visit=>visit(plain)};
  materials.apply(native);
  assert.equal(materials.needsSkyMap,true,'late WebGL selection needs the reflection pass');
  assert.equal(plain.material.visible,false);
  const data = new Float32Array(1030+87+240);
  data.set([.25,2,.4,.6,.7,.8]);
  data[6]=2.5;
  data[1117+7]=.5;
  data[1117+24]=32;
  materials.setSurface(data,7.25);
  materials.setWeather({weather:{east:3,north:4},sun:new T.Vector3(1,0,0)});
  materials.draw(null,321,false);
  const frame = materials.waterFrame;
  assert.equal(frame.time,7.25);
  assert.equal(frame.incident.version,1);
  assert.equal(frame.incident.image.data[0],2.5);
  assert.equal(frame.wind.length(),5);
  assert.equal(frame.release.length,240);
  assert.equal(packWaterRelease({surface:frame})[1064],32);
  const display = new T.Scene();
  materials.enableWebGL(T,display,three.signal);
  materials.enableWebGL(T,display,three.signal);
  assert.equal(display.children.filter(o=>o.name==='Bow spray').length,1);
  const spray = display.getObjectByName('Bow spray');
  assert.equal(spray.visible,true);
  assert.equal(spray.material.uniforms.jets.value[0],32);
  const tile = new T.Mesh(new T.PlaneGeometry(),new T.MeshBasicMaterial({name:'Water'}));
  materials.apply(tile);
  materials.apply(native);
  assert.equal(tile.material.isShaderMaterial,true);
  assert.equal(plain.material.isShaderMaterial,undefined);
  const skyMap = new T.Texture();
  const weather = {weather:{east:3,north:4},sun:new T.Vector3(1,0,0)};
  materials.setWeather(weather,skyMap);
  assert.equal(tile.material.uniforms.skyMap.value,skyMap);
  assert.equal(tile.material.uniforms.hasSky.value,true);
  assert.equal(weather.astronomy,undefined,'WebGL handles stay inside the projection');
  materials.setWeather(weather);
  assert.equal(tile.material.uniforms.hasSky.value,false);
  assert.equal(tile.material.uniforms.incident.value.image.data,frame.incident.image.data);
  materials.setSurface(data.subarray(0,1030));
  assert.equal(spray.visible,false);
  assert.equal(frame.incident.version,2);
  three.abort();
  assert.equal(display.children.length,0);
  materials.draw(null,9,false);
  life.abort();
});

test('near-field sources travel beside the grid and clear on a plain surface', () => {
  const scope = new AbortController();
  const materials = viewMaterials(T,new T.Scene(),0,scope.signal);
  const data = new Float32Array(1030 + 87);
  data[1029] = 2;
  data[1030] = 3;
  data[1116] = 4;
  materials.setSurface(data);
  const {wake, incident} = materials.waterFrame;
  assert.equal(incident.image.data.length,1024);
  assert.equal(incident.image.data.at(-1),2);
  assert.equal(wake.length,87);
  assert.equal(wake[0],3);
  assert.equal(wake.at(-1),4);
  assert.throws(()=>materials.setSurface(data.subarray(0,1116)), /Invalid wave grid/);
  materials.setSurface(data.subarray(0,1030));
  assert.equal(materials.waterFrame.wake.length,0);
  scope.abort();
});

test('both water passes align the ENU tile, padded jets and trail history with the shared GPU block', () => {
  const scope = new AbortController();
  const materials = viewMaterials(T,new T.Scene(),0,scope.signal);
  const packed = Float32Array.from({length:1030+87+240}, (_,i) => i);
  packed[0] = .25;
  packed[1] = 2;
  const frame = () => ({surface:{...materials.waterFrame,time:5.5,wind:new T.Vector2(2,-5)},
    sun:new T.Vector3(.25,.5,.75)});
  materials.setSurface(packed);
  const block = packWaterRelease(frame());
  assert.equal(block.length,1288);
  assert.deepEqual([...block.slice(0,10)],[.25,.5,.75,0,2,-5,1,5.5,.25,2]);
  assert.deepEqual(block.slice(12,1040),packed.slice(2,1030));
  assert.deepEqual(block.slice(1040,1064),packed.slice(1117,1141));
  for (let jet=0; jet<8; jet++) {
    const from=1141+jet*3, offset=1064+jet*4;
    assert.deepEqual([...block.slice(offset,offset+4)],[from,from+1,from+2,0]);
  }
  assert.deepEqual(block.slice(1096),packed.slice(1165));
  materials.setSurface(packed.subarray(0,1117));
  packWaterRelease(frame(),block);
  assert.equal(block[1039],1029);
  assert.ok(block.subarray(1040).every(value => value === 0));
  packWaterRelease({},block);
  assert.ok(block.every(value => value === 0));
  scope.abort();
});

test('the sampled water tile matches both WGSL interpolation endpoints', () => {
  const heights = [-20,-8,-.027,0,.91,8,20];
  const rgba = new Uint8Array(4 * heights.length);
  packIncidentGrid(heights,rgba);
  heights.forEach((sample,i) => {
    const start = 4*i;
    assert.deepEqual(rgba.slice(start,start+2),rgba.slice(start+2,start+4));
    const decoded = (rgba[start]*256 + rgba[start+1])*16/65535 - 8;
    assert(Math.abs(decoded - Math.max(-8,Math.min(8,sample))) <= 8/65535);
  });
});

test('water renders the camera and boat in ENU and restores the Y-up scene even after failure', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const hull = new T.Object3D();
  scene.add(hull);
  hull.position.set(2,3,-8);
  camera.position.set(1,4,-6);
  camera.lookAt(hull.position);
  const before = camera.quaternion.clone();
  const packEarth = earthFrame();
  assert.equal(packEarth(scene,camera,{yUp:true,eyeHeight:-.03},800,600)[251],0);
  const view = placedWaterView(T,(east,north,up,tide,spacing,swell,grid)=>{
    assert(Math.abs(east-1)<1e-8 && Math.abs(north-6)<1e-8 && Math.abs(up-4)<1e-8);
    assert.equal(tide,water.tide);
    assert.equal(spacing,water.spacing);
    assert.deepEqual([...swell],[.5,Math.fround(Math.PI/2),0,0]);
    assert.equal(grid,water.incident.image.data);
    return grid[0] ? -.03 : 3.4;
  });
  const water = {time:21, tide:.1, spacing:2, swell:new T.Vector4(.5,Math.PI/2,0,0), wind:new T.Vector2(3,4),
    incident:{version:1, image:{data:new Float32Array(1024)}}};
  let tile;
  const draw = () => view({render(root,eye,frame) {
    const boat = hull.getWorldPosition(new T.Vector3());
    assert.equal(root,scene);
    assert(boat.distanceTo(new T.Vector3(2,8,3)) < 1e-8);
    assert(eye.position.distanceTo(new T.Vector3(1,6,4)) < 1e-8);
    assert(eye.getWorldDirection(new T.Vector3()).dot(boat.sub(eye.position).normalize()) > .999999);
    assert.equal(frame.eyeHeight,water.incident.version===1 ? 3.4 : -.03);
    assert.equal(packEarth(root,eye,frame,800,600)[251],water.incident.version===1 ? 0 : 1);
    assert.equal(frame.waves.wind,5);
    assert.equal(frame.surface,water);
    assert.equal(frame.waveTime,water.time);
    assert.equal(frame.yUp,false);
    tile=frame.waves.tile;
    throw new Error('device lost');
  }},scene,camera,{yUp:true},water);
  assert.throws(draw,/device lost/);
  assert(camera.quaternion.equals(before));
  assert.deepEqual(hull.getWorldPosition(new T.Vector3()),hull.position);
  assert.equal(tile.version,1);
  assert.equal(tile.image.data[0],128);
  water.incident.image.data[0]=1;
  water.incident.version++;
  assert.throws(draw,/device lost/);
  assert.equal(tile.version,2);
  assert.equal(tile.image.data[0]*256 + tile.image.data[1],Math.round(9*65535/16));
});

test('a slack or collapsed segment cannot swap the two telltale colors', () => {
  const scope = new AbortController();
  const body = new T.Group(), original = new T.Object3D();
  original.name='StaticSheet';
  body.add(original);
  const set = {path:'tapes',knots:2,strips:2,radius:.01,ribbon:true,
    color:0xff0000,alternate:0x00ff00,replaces:original.name};
  const lit = [];
  const draw = bindPaths(body,[set],scope.signal,{apply:mesh=>lit.push(mesh)});
  assert.equal(original.visible,false);
  draw([0,0,0, 0,0,0, 0,0,0, 0,1,0]);
  const tubes = body.getObjectByName('tapes');
  assert.deepEqual(lit,[tubes]);
  const color = new T.Color();
  assert.equal(tubes.count,1);
  tubes.getColorAt(0,color);
  assert.equal(color.getHex(),set.alternate);
  const matrix = new T.Matrix4();
  tubes.getMatrixAt(0,matrix);
  assert.equal(matrix.elements[14],-.5);
  scope.abort();
  assert.equal(original.visible,true);
  assert.equal(body.children.length,1);
});
test('ribbon segments join at the same body knot and reject non-finite samples', () => {
  const scope = new AbortController(), body = new T.Group();
  const set = {path:'sheet', knots:4, strips:1, radius:.01, ribbon:true,
    color:0xff0000, alternate:0x00ff00, replaces:''};
  const draw = bindPaths(body, [set], scope.signal, {apply(){}});
  const start = [1,2,3], shared = [4,2,-1], end = [4,3,-1];
  draw([...start, ...shared, ...end, NaN,0,0]);
  const mesh = body.getObjectByName('sheet');
  assert.equal(mesh.count, 2);
  assert.equal(mesh.material.roughness, .92);
  const matrix = new T.Matrix4();
  for (const [i,side] of [[0,.5],[1,-.5]]) {
    mesh.getMatrixAt(i, matrix);
    const knot = new T.Vector3(0,side,0).applyMatrix4(matrix);
    assert(knot.distanceTo(new T.Vector3(4,-1,-2)) < 1e-6);
    const scale = new T.Vector3().setFromMatrixScale(matrix);
    assert(Math.abs(scale.x-.01)<1e-8 && Math.abs(scale.z-.0018)<1e-8);
  }
  for (const dx of [0, .003, -.003]) {
    const tip = [1+dx,0,-25];
    draw([1,0,0, ...tip, ...tip, ...tip]);
    assert.equal(mesh.count, 1);
    mesh.getMatrixAt(0, matrix);
    const end = new T.Vector3(0,.5,0).applyMatrix4(matrix);
    assert(end.distanceTo(new T.Vector3(1+dx,-25,0))<1e-6);
  }
  draw([0,0,0, 1e-6,0,0, 1e-6,0,0, 1e-6,0,0]);
  assert.equal(mesh.count, 0);
  scope.abort();
});

test('a gated fitting retains its last valid attitude when the guide becomes collinear', () => {
  const scope = new AbortController(), body = new T.Group(), joint = new T.Group();
  joint.name = 'Fit';
  body.add(joint);
  const draw = bindPaths(body, [{layout:'axes', anchors:'Fit', anchorGate:'show',
    strips:1, knots:3}], scope.signal, {});
  draw([0,0,0, 0,0,2, 0,-3,1, 1]);
  const prior = joint.quaternion.clone();
  assert(new T.Vector3(1,0,0).applyQuaternion(prior).distanceTo(new T.Vector3(0,1,0))<1e-6);
  draw([1,2,3, 1,0,0, 1,0,5e-7, 0]);
  assert.equal(joint.visible, false);
  assert.deepEqual(joint.position.toArray(), [1,3,-2]);
  assert(joint.quaternion.equals(prior));
  scope.abort();
  assert.equal(joint.visible, true);
  assert(joint.quaternion.equals(new T.Quaternion()));
});

test('oriented pins stay on their parent mesh as the body and sail rotate', () => {
  const scope = new AbortController();
  const body = new T.Group(), spar = new T.Group(), first = new T.Group(), second = new T.Group();
  body.add(spar);
  spar.add(first,second);
  body.position.set(3,20,-4);
  body.rotation.z=.6;
  spar.position.set(-1,.1,.1);
  first.name='Face';
  second.name=T.PropertyBinding.sanitizeNodeName('Face.001');
  first.rotation.y=.1;
  const rest=first.quaternion.clone();
  const draw=bindPaths(body,[{layout:'frames',anchors:'Face,Face.001',strips:2,knots:2}],scope.signal,{});
  const normal = new T.Vector3(0,0,1);
  for (const pitch of [.4,-.8]) {
    spar.rotation.x=pitch;
    draw([1,2,3, 0,1,0, 1,2,4, 0,-1,0]);
    for (const [i,node] of [first,second].entries()) {
      const centre = body.worldToLocal(node.getWorldPosition(new T.Vector3()));
      assert.ok(centre.distanceTo(new T.Vector3(1,3+i,-2)) < 1e-6);
      const axis = normal.clone().applyQuaternion(node.quaternion).applyQuaternion(spar.quaternion);
      assert.ok(axis.distanceTo(new T.Vector3(0,0,i?1:-1)) < 1e-6);
    }
  }
  scope.abort();
  assert.ok(first.quaternion.equals(rest));
  assert.equal(first.position.length(),0);
});

test('a moving adjuster keeps its upper clevis on the cable under parent rotations', () => {
  const scope = new AbortController();
  const body = new T.Group(), spar = new T.Group(), strap = new T.Group();
  body.add(spar);
  spar.add(strap);
  body.position.set(1,2,-4);
  body.rotation.z = .6;
  spar.position.set(-1,.1,.1);
  strap.name = 'Adjuster';
  strap.rotation.x = .3;
  const rest = strap.quaternion.clone();
  const draw = bindPaths(body,[{layout:'axes', anchors:'Adjuster', strips:1, knots:3}],scope.signal,{});
  for (const angle of [-.45,.7]) {
    spar.rotation.y = angle;
    const s = Math.sin(angle), c = Math.cos(angle);
    draw([2,0,.9, -c,0,s, s,0,c]);
    const top = body.worldToLocal(strap.localToWorld(new T.Vector3(0,.2,0)));
    assert.ok(top.distanceTo(new T.Vector3(2+.2*s,.9+.2*c,0)) < 1e-7);
    const lug = body.worldToLocal(strap.localToWorld(new T.Vector3(.01,0,0)));
    assert.ok(lug.distanceTo(new T.Vector3(2-.01*c,.9+.01*s,0)) < 1e-7);
  }
  scope.abort();
  assert.ok(strap.quaternion.equals(rest));
  assert.equal(strap.position.length(),0);
});

test('an empty player frame retires the sampled sea and every release channel', () => {
  const scope = new AbortController(), scene = new T.Scene();
  const materials = viewMaterials(T,scene,.25,scope.signal);
  const spray = scene.getObjectByName('Bow spray');
  const packed = new Float32Array(1030+87+240).fill(.5);
  packed[1] = 2;
  materials.setSurface(packed,4);
  const block = packWaterRelease({surface:materials.waterFrame});
  assert.equal(block[7],4);
  assert.equal(spray.visible,true);
  materials.setSurface(new Float32Array());
  materials.draw(new T.PerspectiveCamera(),90);
  const frame = materials.waterFrame;
  assert.equal(frame.time,90);
  assert.equal(frame.spacing,0);
  assert.equal(frame.tide,.25);
  assert.equal(frame.packed,undefined);
  assert.equal(frame.release,undefined);
  assert.equal(frame.wake,undefined);
  assert.equal(frame.incident.version,2);
  assert.ok(frame.incident.image.data.every(x=>x===0));
  assert.deepEqual(frame.swell.toArray(),[0,0,0,0]);
  assert.ok(packWaterRelease({surface:frame},block).every(x=>x===0));
  assert.equal(spray.visible,false);
  const {tracks,jets} = spray.material.uniforms;
  assert.ok(tracks.value.every(x=>x===0) && jets.value.every(x=>x===0));
  materials.setSurface();
  assert.equal(frame.incident.version,2);
  materials.setSurface(packed,0);
  materials.draw(new T.PerspectiveCamera(),91);
  assert.equal(materials.waterFrame.time,0);
  assert.equal(spray.visible,true);
  scope.abort();
});

test('only displacement sources reach inspection and releases clear with a change of vessel', () => {
  const scope = new AbortController(), scene = new T.Scene();
  const materials = viewMaterials(T,scene,0,scope.signal);
  const spray = scene.getObjectByName('Bow spray');
  const data = new Float32Array(1030+87+240);
  const start = 1030+87;
  data[start+7] = .5;
  data[start+24+5] = .002;
  data[data.length-1] = 9;
  materials.setSurface(data);
  assert.equal(materials.waterFrame.wake.length,87);
  assert.equal(spray.visible,true);
  const {jets,tracks} = spray.material.uniforms;
  assert.equal(jets.value[5],Math.fround(.002));
  assert.equal(tracks.value.at(-1),9);
  materials.setSurface(data.subarray(0,1030));
  assert.equal(spray.visible,false);
  assert.equal(jets.value[5],0);
  assert.equal(tracks.value.at(-1),0);
  scope.abort();
  assert.equal(scene.getObjectByName('Bow spray'),undefined);
});
