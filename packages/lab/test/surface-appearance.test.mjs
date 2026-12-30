import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {test} from 'node:test';
import * as THREE from '../viewer/vendor/three.module.mjs';
import {viewMaterials} from '../viewer/material-bindings.mjs';
import {sceneBuffers} from '../viewer/modelica-mesh-buffers.mjs';
import {MeshStandardMaterial, RepeatWrapping, ShaderLib, Texture} from '../viewer/vendor/three.module.mjs';
import {modelicaTextureAddress} from '../viewer/modelica-textures.mjs';
import {applySurfaceAppearance, bindSurfaceProgram, projectSurfaceAppearance} from '../viewer/surface-appearance.mjs';
import {SurfaceFragmentStage, surfaceRoles} from '../viewer/generated/earth-materials.mjs';
import {surfaceExposure} from '../viewer/generated/scene-projections.mjs';
import widgets,{Season,SurfaceStore} from '../viewer/gui-actions.mjs';
import {siteAt, weatherAt} from '../viewer/weather-timeline.mjs';

test('local winter follows the forecast date and the explicit season can override it', () => {
  const {initialValue,choices}=widgets.season;
  assert.equal(initialValue,'auto');
  assert.deepEqual(choices.map(c=>c.value),['auto','spring','summer','autumn','winter']);
  const at=(utc,latitude,value='auto',winterSnowline=0)=>
    Season({utc,latitude,winterSnowline,kelvin:263.15,altitudeDatum:0,choice:choices.findIndex(c=>c.value===value)});
  const january=1736899200,july=1752537600;
  assert.ok(at(january,40).snowline<0);
  assert.ok(at(july,40).snowline>3700);
  assert.ok(at(july,-40).snowline<0);
  assert.ok(at(january,0).snowline>4500);
  assert.equal(at(january,37.8,'auto',1800).snowline,1800);
  assert.ok(at(january,37.8,'winter',1800).snowline<0);
  assert.equal(at(july,40,'winter').winter,1);
  assert.equal(at(january,40,'summer').winter,0);
  assert.ok(at(january,40,'spring').snowline<2850);
  assert.ok(at(january,40,'autumn').snowline>3000);
});

test('automatic snow follows site temperature and local elevation, including forecast edits', () => {
  const utc=Date.UTC(2026,11,30)/1000, latitude=37.62;
  const line=(altitudeDatum,kelvin=siteAt(utc,0,{altitudeDatum}).values.kelvin,choice=0)=>
    Season({utc,latitude,kelvin,altitudeDatum,winterSnowline:0,choice}).snowline;
  const coastal=line(0), alpine=line(3000);
  assert.ok(coastal>2300 && coastal<2310);
  assert.ok(Math.abs(coastal-alpine-3000)<1e-6);
  assert.ok(line(0,288.15,4)<0,'explicit winter still overrides a warm day');
  const timeline={epoch:utc,frames:[{utc,values:{kelvin:286.15}}],
    overrides:[{time:4,values:{kelvin:268.15}},{time:8,clear:true,values:{}}]};
  const at=t=>line(300,weatherAt(timeline,t).values.kelvin);
  assert.ok(Math.abs(at(0)-2000)<1e-6,'local forecast already includes the site elevation');
  assert.ok(at(4)<0);
  assert.equal(at(8),at(0));
});

test('near and distant tree materials distinguish conifers from deciduous crowns', () => {
  const controller=new AbortController();
  const controls=viewMaterials(THREE,new THREE.Scene(),undefined,controller.signal);
  const season=new THREE.Vector4(0,1,0,3200);
  controls.setWeather({weather:{east:1,north:2},sun:new THREE.Vector3(),astronomy:{seasonState:{value:season}}});
  assert.equal(surfaceExposure({name:'Canopy'}),0);
  for (const patch of ['Lafayette region','approaches','airport']) {
    assert.equal(surfaceExposure({name:'NAIP natural color, '+patch}),2);
  }
  assert.equal(surfaceExposure({name:'River surface'}),0);
  for(const [name,evergreen] of [['Conifer canopy',true],['Needle sprays',true],['Deciduous canopy',false],['Leaf sprays',false]]) {
    const material=new MeshStandardMaterial({name});
    if(evergreen)material.userData.evergreen=true;
    controls.apply(new THREE.Mesh(new THREE.BoxGeometry(),material),true);
    const shader={...ShaderLib.standard,uniforms:{}};
    material.onBeforeCompile(shader);
    assert.equal(shader.uniforms.surfaceClass.value,4);
    assert.equal(shader.uniforms.surfaceEvergreen.value,Number(evergreen));
    assert.deepEqual(shader.uniforms.seasonState.value.toArray(),season.toArray());
    assert.match(shader.fragmentShader,/earthSeasonCover/);
  }
  controller.abort();
});

test('puddles survive a pause and recede over twelve simulated hours after the last rain', () => {
  let previous=-1, state={water:0,pack:0,drySeconds:0};
  const step=(seconds,rain=0,snow=0)=>{
    state=SurfaceStore({seconds,previous,rain,snow,
      priorWater:state.water,priorSnow:state.pack,priorDry:state.drySeconds});
    previous=seconds;
    return state;
  };
  assert.equal(step(0).water,0);
  const wet=step(60,18);
  assert.ok(wet.water>0.95);
  assert.equal(step(60).water,wet.water);
  assert.equal(state.impact,0);
  assert.equal(step(21660).water,wet.water/2);
  assert.equal(step(43260).water,0);
  assert.ok(step(0,0,2.2).pack>0);
  assert.ok(step(120,0,2.2).pack>0.95);
  assert.equal(step(0).pack,0);
});

test('weather coats paving, grass and roofs while keeping sheltered materials dry', () => {
  const names=['Asphalt','Ground','Shingles','Interior concrete floor','Cockpit metal','Glass'];
  assert.deepEqual(names.map(name=>surfaceExposure({name})),[1,2,3,0,0,0]);
  const controller=new AbortController();
  const controls=viewMaterials(THREE,new THREE.Scene(),undefined,controller.signal);
  const road=new MeshStandardMaterial({name:'Asphalt'});
  controls.apply(new THREE.Mesh(new THREE.PlaneGeometry(),road),true);
  const shader={...ShaderLib.standard,uniforms:{}};
  road.onBeforeCompile(shader);
  const film=new THREE.Vector4(0.8,0,1,17);
  controls.setWeather({weather:{east:1,north:2},sun:new THREE.Vector3(),astronomy:{depositState:{value:film}}});
  assert.equal(road.defines.LAB_SURFACE_WEATHER,1);
  assert.equal(shader.uniforms.surfaceClass.value,1);
  assert.deepEqual(shader.uniforms.depositState.value.toArray(),film.toArray());
  controller.abort();
});

test('textured road and airfield asphalt keep their PBR maps under the repair and weather layers', () => {
  const controller=new AbortController();
  const controls=viewMaterials(THREE,new THREE.Scene(),undefined,controller.signal);
  const map=new Texture(),normalMap=new Texture(),roughnessMap=new Texture();
  for(const [name,paved] of [['Asphalt',true],['Grooved asphalt 10/28',true],
    ['Asphalt 05/23',true],['Concrete',false],['Fixtures and paint',false]]){
    const material=new MeshStandardMaterial({name,map,normalMap,roughnessMap});
    const tile=new THREE.Mesh(new THREE.PlaneGeometry(),material);
    controls.apply(tile,true);
    const shader={...ShaderLib.standard,uniforms:{}};
    material.onBeforeCompile(shader);
    assert.equal(Boolean(material.defines.LAB_SURFACE_PAVEMENT),paved,name);
    assert.equal(material.defines.LAB_SURFACE_WEATHER,1,name);
    assert.equal(material.map,map);
    assert.equal(material.normalMap,normalMap);
    assert.equal(material.roughnessMap,roughnessMap);
    if(paved){
      const start=shader.fragmentShader.indexOf('#ifdef LAB_SURFACE_PAVEMENT',shader.fragmentShader.indexOf('void main()'));
      const pass=shader.fragmentShader.slice(start,shader.fragmentShader.indexOf('#elif',start));
      assert.doesNotMatch(pass,/USE_MAP/);
      assert.match(pass,/earthPavementGrain[\s\S]*if\s*\([^)]*\)\s*\{[\s\S]*earthPavementFissures[\s\S]*earthPavementTint[\s\S]*roughnessFactor\s*=/);
    }
  }
  controller.abort();
});

test('interior tile fixtures light nearby rooms at dusk and retire with their source scene', () => {
  const controller=new AbortController();
  const scene=new THREE.Scene(), tile=new THREE.Group();
  const controls=viewMaterials(THREE,scene,undefined,controller.signal);
  const receiver=new MeshStandardMaterial({name:'Interior 4'});
  tile.add(new THREE.Mesh(new THREE.BoxGeometry(),receiver));
  tile.userData.roomLights=[[2,7,173,6,18,1,0.7,0.4],[600,7,176,6,18,1,0.7,0.4]];
  controls.apply(tile,true);
  scene.add(tile);
  const shader={...ShaderLib.standard,uniforms:{}};
  receiver.onBeforeCompile(shader);
  assert.equal(receiver.defines.LAB_SURFACE_ROOM,1);
  const {roomCount,roomData}=shader.uniforms;
  const draw=up=>{
    controls.setWeather({weather:{east:0,north:0},sun:new THREE.Vector3(0,0,up)});
    controls.draw({position:new THREE.Vector3(1,171,-7)},0);
    return roomData.value[4];
  };
  const night=draw(-1);
  assert.deepEqual(Array.from(roomData.value.slice(0,4)),[2,173,-7,6]);
  assert.equal(roomCount.value,1);
  assert.ok(draw(1)<night);
  tile.removeFromParent();
  draw(-1);
  assert.equal(roomCount.value,0);
  controller.abort();
});

test('Modelica selects scenery materials, camera layers and treatment precedence', () => {
  const role = (name, material = '') => surfaceRoles({name}, {name: material});
  assert.deepEqual(role('Terrain1', 'Runway ASPHALT'), {
    detail: 'pavement', ground: true, visible: true, water: false, distant: false, coated: true, treeMotion: 0,
  });
  assert.equal(role('Terrain1', 'broadleaf').detail, 'grass');
  assert.deepEqual(role('Forest', 'tree-02'), {
    detail: 'crown', ground: false, visible: false, water: false, distant: true, coated: true, treeMotion: 0,
  });
  assert.equal(role('Linden', 'Tree bark').treeMotion, 1);
  assert.equal(role('Maple', 'Leaves').treeMotion, 2);
  assert.equal(role('Canopy', 'Deciduous canopy').treeMotion, 2);
  assert.equal(role('Facade', 'Bark panels').treeMotion, 0);
  assert.equal(role('Runway paint').coated, true);
  assert.equal(role('Hangar').visible, true);
  assert.equal(role('Lafayette_water').water, true);
  assert.equal(role('Lafayette_water_Bridge').water, false);
  assert.equal(role('Vehicle', 'street-tree-02').detail, undefined);
});

test('tree geometry and shadow maps share the survey wind and simulation time', () => {
  const controller = new AbortController();
  const controls = viewMaterials(THREE, new THREE.Scene(), undefined, controller.signal);
  const source = new MeshStandardMaterial({name:'Leaves', alphaTest:0.42, map:new Texture()});
  const tree = new THREE.InstancedMesh(new THREE.BoxGeometry(), source, 1);
  controls.apply(tree, true);
  const draw = {...ShaderLib.standard, uniforms:{}}, depth = {...ShaderLib.depth, uniforms:{}};
  source.onBeforeCompile(draw);
  tree.customDepthMaterial.onBeforeCompile(depth);
  for (const pass of [draw, depth]) {
    assert.match(pass.vertexShader, /treeView=earthTreeRange\(/);
    assert.match(pass.vertexShader, /treeCoverage=treeView\.x;\s*if\(treeDetail>=0\.0 && treeView\.y>0\.0\)\{\s*transformed\.xz=earthTreeMotion\(/);
    assert.match(pass.fragmentShader, /earthTreeMask/);
  }
  assert.equal(draw.uniforms.treeDetail.value,0);
  assert.equal(draw.uniforms.treeWind, depth.uniforms.treeWind);
  assert.equal(draw.uniforms.treeMotion.value, 2);
  assert.equal(tree.customDepthMaterial.alphaTest, source.alphaTest);
  controls.setWeather({weather:{east:5, north:-2}, sun:new THREE.Vector3(), simulationTime:4});
  assert.deepEqual(depth.uniforms.treeWind.value.toArray(), [5,-2]);
  assert.equal(draw.uniforms.treeTime.value, 4);
  controller.abort();
});

test('paired tree meshes overlap only inside the shared crossfade band', () => {
  const controller = new AbortController();
  const controls = viewMaterials(THREE, new THREE.Scene(), undefined, controller.signal);
  const batch = treeDetail => {
    const source = new MeshStandardMaterial();
    source.userData = {treeDetail, treeMotion:2};
    const mesh = new THREE.InstancedMesh(new THREE.BoxGeometry(), source, 2);
    for (const i of [0,1]) {
      mesh.setMatrixAt(i, new THREE.Matrix4().makeTranslation(i*200, 170, 0));
      mesh.setColorAt(i, new THREE.Color(i, 1-i, 0));
    }
    controls.apply(mesh, true);
    return mesh;
  };
  const close = batch('near'), distant = batch('far');
  const draw = (x,y) => controls.draw({position:new THREE.Vector3(x,y,0)},0);
  draw(0, 171);
  assert.equal(close.count,1);
  assert.equal(distant.count,1);
  assert.equal(close.material.defines.LAB_SURFACE_TREE,1);
  assert.equal(distant.material.defines.LAB_SURFACE_TREE,1);
  assert.equal(distant.instanceMatrix.array[12],200);
  draw(0,235);
  assert.equal(close.count,1);
  assert.equal(distant.count,2);
  assert.equal(close.userData.treeTransition,true);
  assert.equal(distant.userData.treeTransition,true);
  for(const [mesh,detail] of [[close,1],[distant,-1]]){
    const shader={...ShaderLib.depth,uniforms:{}};
    mesh.customDepthMaterial.onBeforeCompile(shader);
    assert.equal(shader.uniforms.treeDetail.value,detail);
  }
  draw(0,250);
  assert.equal(close.count,0);
  assert.equal(distant.count,2);
  assert.equal(distant.userData.treeTransition,false);
  draw(0,500);
  draw(200,500);
  assert.equal(close.count,0);
  assert.equal(distant.count,2);
  draw(200,171);
  assert.equal(close.instanceMatrix.array[12],200);
  assert.equal(close.instanceColor.array[0],1);
  assert.equal(distant.instanceMatrix.array[12],0);
  assert.equal(distant.instanceColor.array[0],0);
  controller.abort();
});

test('distant instances skip root reads until the eye returns to the original bounds', () => {
  const controller=new AbortController();
  const controls=viewMaterials(THREE,new THREE.Scene(),undefined,controller.signal);
  const material=new MeshStandardMaterial();
  material.userData={treeDetail:'near',treeMotion:2};
  const mesh=new THREE.InstancedMesh(new THREE.BoxGeometry(),material,2);
  mesh.setMatrixAt(0,new THREE.Matrix4().makeTranslation(0,160,0));
  mesh.setMatrixAt(1,new THREE.Matrix4().makeTranslation(50,220,0));
  let reads=0;
  mesh.instanceMatrix.array=new Proxy(mesh.instanceMatrix.array,{
    get(target,key) {
      const value=target[key];
      if (typeof value==='number') reads++;
      return typeof value==='function' && key!=='constructor' ? value.bind(target) : value;
    },
  });
  controls.apply(mesh,true);
  const draw=(x,y)=>controls.draw({position:new THREE.Vector3(x,y,0)},0);
  draw(0,500);
  assert.equal(mesh.count,0);
  reads=0;
  draw(1,505);
  draw(300,160);
  assert.equal(reads,0);
  draw(50,285);
  assert.ok(reads>0);
  assert.equal(mesh.count,1);
  assert.equal(mesh.instanceMatrix.array[13],220);
  assert.equal(mesh.userData.treeTransition,true);
  controller.abort();
});

function parkedLevels(T) {
  const controller=new AbortController();
  const controls=viewMaterials(T,new THREE.Scene(),undefined,controller.signal);
  const cars=[0,1,2].map(carDetail=>{
    const material=new T.MeshStandardMaterial();
    material.userData={carDetail};
    const mesh=new T.InstancedMesh(new THREE.BoxGeometry(),material,3);
    for(const [i,x] of [0,80,300].entries()){
      mesh.setMatrixAt(i,new THREE.Matrix4().makeTranslation(x,170,0));
      mesh.setColorAt(i,new THREE.Color(i===0?1:0,i===1?1:0,i===2?1:0));
    }
    controls.apply(mesh,true);
    return mesh;
  });
  const count=(x,y=171)=>{
    controls.draw({position:new THREE.Vector3(x,y,0)},0);
    return cars.map(mesh=>mesh.count);
  };
  assert.deepEqual(count(0),[1,1,1]);
  assert.deepEqual(cars.map(mesh=>mesh.instanceMatrix.array[12]),[0,80,300]);
  assert.deepEqual(count(300),[1,0,2]);
  assert.equal(cars[0].instanceColor.array[2],1);
  assert.deepEqual(count(0,500),[0,0,3]);
  assert.deepEqual(count(300,500),[0,0,3]);
  assert.deepEqual(count(0),[1,1,1]);
  assert.equal(cars[0].instanceColor.array[0],1);
  for(const mesh of cars)mesh.dispose();
  assert.deepEqual(count(300),[1,1,1]);
  controller.abort();
}

test('each parked vehicle keeps one level and its paint as the eye moves', () => parkedLevels(THREE));

test('Modelica instance buffers keep parked paint aligned and retire disposed batches', () => {
  class Node {traverse(visit){visit(this);}}
  const buffers=sceneBuffers({},{...THREE,Object3D:Node});
  parkedLevels({...THREE,...buffers,WebGLRenderer:undefined});
});

test('distant facades need only the wall grid and keep a separate program from glazing', () => {
  const wall=new MeshStandardMaterial();
  wall.userData.facadeGrid=true;
  const uniforms={viewTime:{value:10}};
  bindSurfaceProgram(wall,{uniforms});
  assert.equal(wall.defines.USE_UV,1);
  assert.equal(wall.defines.LAB_SURFACE_FACADE,1);
  assert.equal(wall.defines.LAB_SURFACE_WINDOW,undefined);
  const key=wall.customProgramCacheKey();
  wall.userData={closedWindow:true,roomAnchor:true};
  wall.emissiveMap=new Texture();
  bindSurfaceProgram(wall,{uniforms});
  assert.equal(wall.defines.LAB_SURFACE_FACADE,undefined);
  assert.equal(wall.defines.LAB_SURFACE_WINDOW,1);
  assert.equal(wall.defines.LAB_SURFACE_ANCHOR,1);
  assert.notEqual(wall.customProgramCacheKey(),key);
  const shader={vertexShader:'#include <begin_vertex>',uniforms:{}};
  wall.onBeforeCompile(shader);
  assert.match(shader.vertexShader,/roomAnchor=_room_anchor;/);
  assert.match(shader.fragmentShader,/varying vec3 roomAnchor;/);
});

test('Modelica samples the sail texture edge without wrapping across the cloth', () => {
  const cloth = new Texture();
  assert.deepEqual(modelicaTextureAddress(cloth), ['clamp-to-edge', 'clamp-to-edge']);
  cloth.wrapS = RepeatWrapping;
  assert.deepEqual(modelicaTextureAddress(cloth), ['repeat', 'clamp-to-edge']);
});

test('Hobie sail prints share the model declaration across renderer adapters', async () => {
  const file = new URL('../../../modelica/packs/RumPakStd/Entities/Hobie16/Resources/Visualization/sail-appearance.json', import.meta.url);
  const surfaces = JSON.parse(await readFile(file, 'utf8'));
  const raceNumber = new Texture();
  const programKeys = [];
  for (const declaration of Object.values(surfaces)) {
    const material = new MeshStandardMaterial();
    applySurfaceAppearance(material, declaration, {raceNumber});
    assert.deepEqual(material.userData.surfaceAppearance, {
      wovenFabric: true,
      print: {map: raceNumber, uv: declaration.print.uv},
    });
    const shader = {...ShaderLib.standard, uniforms:{}};
    material.onBeforeCompile(shader);
    assert.equal(shader.vertexShader, ShaderLib.standard.vertexShader);
    assert.equal(shader.fragmentShader, SurfaceFragmentStage);
    assert.equal(shader.uniforms.surfacePrint.value, raceNumber);
    assert.deepEqual(shader.uniforms.surfacePrintUv.value, declaration.print.uv);
    programKeys.push(material.customProgramCacheKey());
  }
  assert.equal(programKeys[0], programKeys[1], 'Both UV rectangles use the same shader');
});

test('a late decal uses the renderer texture and preserves the shared native material', () => {
  const source={userData:{name:'sail'}}, target=new MeshStandardMaterial();
  const uniforms={viewTime:{value:5}}, decal={texture:'raceNumber',uv:[0.2,0.4,0.1,0.2]};
  const original={image:{}}, projection=new Texture(original.image);
  let uploads=0;
  const texture=value=>{
    assert.equal(value, original);
    uploads++;
    return projection;
  };
  bindSurfaceProgram(target,{uniforms});
  applySurfaceAppearance(source,{wovenFabric:true,print:decal},{raceNumber:original});
  projectSurfaceAppearance(source,target,texture);
  const version=target.version;
  projectSurfaceAppearance(source,target,texture);
  assert.equal(uploads,2,'each frame can refresh a changed canvas');
  assert.equal(target.version,version,'no recompile for unchanged material bindings');
  assert.equal(source.userData.surfaceAppearance.print.map,original);
  assert.equal(target.userData.surfaceAppearance.print.map,projection);
  const shader={uniforms:{}};
  target.onBeforeCompile(shader);
  assert.equal(shader.fragmentShader,SurfaceFragmentStage);
  assert.equal(shader.uniforms.surfacePrint.value,projection);
  assert.equal(shader.uniforms.viewTime,uniforms.viewTime);
  assert.equal(target.defines.LAB_SURFACE_PRINT,1);
  assert.equal(target.defines.LAB_SURFACE_WOVEN,1);
  delete source.userData.surfaceAppearance;
  projectSurfaceAppearance(source,target,texture);
  assert.equal(target.defines.LAB_SURFACE_PRINT,undefined);
  assert.equal(target.defines.LAB_SURFACE_WOVEN,undefined);
});

test('Purdue shares aerial albedo across terrain levels and leaves pavement independent', async () => {
  const source = '../../../modelica/packs/RumPakStd/Worlds/PurdueAirport/Resources/Visualization/';
  const bytes = await readFile(new URL(source + 'PurdueAirport.glb', import.meta.url));
  const gltf = JSON.parse(bytes.toString('utf8', 20, 20 + bytes.readUInt32LE(12)));
  const photos = gltf.materials.filter(m => m.name.startsWith('NAIP '));
  assert.equal(photos.length, 3);
  const factors = photos.map(({pbrMetallicRoughness: pbr}) => {
    assert.ok(pbr.baseColorTexture);
    const [r, g, b, a] = pbr.baseColorFactor;
    assert.ok(0 < r && r < g && 0 < b && b < g && g < 1);
    assert.equal(a, 1);
    return pbr.baseColorFactor;
  });
  assert.deepEqual(factors[0], factors[1]);
  assert.deepEqual(factors[1], factors[2]);
  const paved = gltf.materials.filter(m => /asphalt/i.test(m.name) && m.pbrMetallicRoughness.baseColorTexture);
  assert.equal(paved.length, 2);
  for (const {pbrMetallicRoughness: pbr} of paved) {
    assert.deepEqual(pbr.baseColorFactor ?? [1, 1, 1, 1], [1, 1, 1, 1]);
  }
});
