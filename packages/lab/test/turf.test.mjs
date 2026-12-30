import assert from 'node:assert/strict';
import test from 'node:test';
import {sceneKit as T} from '../viewer/frames.mjs';
import {viewMaterials} from '../viewer/material-bindings.mjs';
import {mountDistricts} from '../viewer/worlds/city/districts.mjs';

function runtime() {
  const changes = [], calls = [], removed = [], eyes = [];
  class Turf {
    static accepts(name) { return ['Lawn','Asphalt','Exterior'].includes(name); }
    add(id,name,positions,indices) {
      assert.ok(positions instanceof Float32Array);
      assert.ok(indices instanceof Uint32Array);
      calls.push({id,name,positions:[...positions],indices:[...indices]});
    }
    remove(id) { removed.push(id); }
    update(...eye) { eyes.push(eye); return changes.splice(0); }
    free() { removed.push('free'); }
  }
  return {Turf,changes,calls,removed,eyes};
}

const material = name => new T.MeshStandardMaterial({name});
const face = name => new T.Mesh(new T.PlaneGeometry(),material(name));
const tick = () => new Promise(resolve => setImmediate(resolve));

test('water shaders preserve the original survey masks and leave the generic ocean plane out', async () => {
  const {Turf,calls} = runtime();
  class WaterMasks extends Turf {
    static accepts(name) { return name==='Wabash' || name==='River surface'; }
  }
  const scene = new T.Scene(), scenery = new T.Group(), life = new AbortController();
  const river = face('Wabash'), still = face('River surface'), ocean = face('Water');
  river.material.userData.waterFlow = [1,0,0,0];
  scenery.add(river,ocean);
  scene.add(scenery);
  const surface = viewMaterials(T,scene,undefined,life.signal);
  surface.apply(scene,true);
  const tile = {id:'water',near:'one',far:'one',minX:-5,maxX:5,minZ:-5,maxZ:5};
  const layers = mountDistricts(scenery,{tiles:[tile]},null,life.signal,null,
    mesh=>surface.apply(mesh,true),[],async () => still,WaterMasks);
  layers.update(0,0);
  await tick();
  assert.equal(river.material.name,'Channel');
  assert.equal(still.material,ocean.material);
  assert.deepEqual(calls.map(c=>c.name),['Wabash','River surface']);
  life.abort();
});

test('an invalid turf primitive leaves the rest of its streamed tile intact', async t => {
  const {Turf,calls,removed} = runtime();
  const warn = t.mock.method(console,'warn',()=>{});
  class Checked extends Turf {
    add(id,name,positions,indices) {
      if (indices.length%3) throw new Error('Invalid turf source triangle indices');
      super.add(id,name,positions,indices);
    }
  }
  const scene = new T.Group(), group = new T.Group(), life = new AbortController();
  const road = face('Asphalt');
  road.geometry.setIndex([0,1]);
  group.add(face('Lawn'),road,face('Exterior'));
  const tile = {id:'tile',near:'one',far:'one',minX:-5,maxX:5,minZ:-5,maxZ:5};
  const layers = mountDistricts(scene,{tiles:[tile]},null,life.signal,null,null,[],async () => group,Checked);
  layers.update(0,0);
  await tick();
  assert.equal(group.parent,scene);
  assert.equal(layers.stats().near,1);
  assert.deepEqual(calls.map(c=>c.name),['Lawn','Exterior']);
  assert.equal(warn.mock.callCount(),1);
  assert.match(warn.mock.calls[0].arguments.join(' '),/Asphalt.*Invalid turf source/);
  life.abort();
  assert.deepEqual(removed,[calls[0].id,calls[1].id,'free']);
});

test('resident survey triangles enter once in world coordinates and leave on tile retirement or abort', async () => {
  const {Turf,calls,removed,eyes} = runtime();
  const scene = new T.Group(), staticLayer = new T.Group();
  const data = new T.InterleavedBuffer(new Float32Array([0,1,2,99, 1,1,2,99, 0,1,3,99, 1,1,3,99]),4);
  const geometry = new T.BufferGeometry().setIndex([0,1,2,1,2,3]);
  geometry.setAttribute('position',new T.InterleavedBufferAttribute(data,3,0));
  geometry.addGroup(0,3,0);
  geometry.addGroup(3,3,1);
  staticLayer.position.set(-3,8,15);
  staticLayer.add(new T.Mesh(geometry,[material('Lawn'),material('Asphalt')]),face('Wall'));
  const tile = {id:'tile',near:'one',far:'one',minX:-20,maxX:20,minZ:-20,maxZ:20};
  const initial = [{tile,level:'near',payload:face('Exterior')}];
  scene.add(staticLayer,initial[0].payload);
  const life = new AbortController();
  const layers = mountDistricts(scene,{tiles:[tile]},null,life.signal,null,null,initial,async () => face('Lawn'),Turf);
  assert.deepEqual(calls.map(c=>c.name),['Lawn','Asphalt','Exterior']);
  assert.deepEqual(calls[0].positions,[-3,9,17, -2,9,17, -3,9,18, -2,9,18]);
  assert.deepEqual(calls[0].indices,[0,1,2]);
  assert.deepEqual(calls[1].indices,[1,2,3]);
  const visit = x => layers.update(x,0,x,0,0,{position:new T.Vector3(x,25,0)});
  visit(0);
  visit(0);
  assert.equal(calls.length,3);
  assert.deepEqual(eyes[0],[0,25,0]);
  visit(1e6);
  assert.deepEqual(removed,[calls[2].id]);
  visit(0);
  await tick();
  assert.equal(calls[3].name,'Lawn');
  assert.equal(new Set(calls.map(c=>c.id)).size,4);
  life.abort();
  assert.deepEqual(removed,[calls[2].id,calls[3].id,calls[0].id,calls[1].id,'free']);
  layers.close();
  assert.equal(removed.length,5);
});

function patch(key, empty=false) {
  return {
    key:()=>key,
    positions:()=>new Float32Array(empty ? [] : [0,0,0, 1,0,0, 0,1,0]),
    colors:()=>new Float32Array(12).fill(1),
    normals:()=>new Float32Array(9),
    uv:()=>new Float32Array(6),
    indices:()=>new Uint32Array([0,1,2]),
    free(){ this.freed = true; },
  };
}

test('nearby blades share one weather material, receive shadows, and release changed and retired buffers', () => {
  const {Turf,changes} = runtime();
  const scene = new T.Scene(), scenery = new T.Group(), life = new AbortController();
  scene.add(scenery);
  const surface = viewMaterials(T,scene,undefined,life.signal);
  const layers = mountDistricts(scenery,{tiles:[]},null,life.signal,null,
    mesh=>surface.apply(mesh,true),[],null,Turf);
  const update = (...patches) => {
    changes.push(...patches);
    layers.update(0,0,0,0,0,{position:new T.Vector3()});
    assert.ok(patches.every(p=>p.freed));
  };
  update(patch('a'),patch('b'));
  const [a,b] = scenery.children;
  assert.equal(a.material,b.material);
  assert.equal(a.castShadow,false);
  assert.equal(a.receiveShadow,true);
  assert.equal(a.geometry.attributes.color.itemSize,4);
  assert.equal(a.material.side,T.DoubleSide);
  assert.equal(a.material.vertexColors,true);
  assert.equal(a.material.name,'Lawn sprouts');
  assert.equal(a.material.defines.LAB_SURFACE_TREE,1);
  assert.equal(a.material.defines.LAB_SURFACE_GRASS,undefined);
  const shader = {...T.ShaderLib.standard,uniforms:{}};
  a.material.onBeforeCompile(shader);
  surface.setWeather({simulationTime:123,weather:{east:3,north:-7},sun:new T.Vector3(),
    astronomy:{depositState:{value:new T.Vector4(0,.4,0,0)},seasonState:{value:new T.Vector4(0,0,1,57)}}});
  assert.equal(shader.uniforms.treeMotion.value,3);
  assert.equal(shader.uniforms.treeTime.value,123);
  assert.deepEqual(shader.uniforms.treeWind.value.toArray(),[3,-7]);
  assert.equal(shader.uniforms.depositState.value.y,.4);
  assert.equal(shader.uniforms.seasonState.value.w,57);
  let retired = 0, disposed = 0;
  for (const mesh of [a,b]) mesh.geometry.addEventListener('dispose',()=>retired++);
  a.material.addEventListener('dispose',()=>disposed++);
  update(patch('a',true),patch('b'));
  assert.equal(retired,2);
  assert.equal(disposed,0);
  assert.equal(scenery.children.length,1);
  scenery.children[0].geometry.addEventListener('dispose',()=>retired++);
  life.abort();
  assert.equal(scenery.children.length,0);
  assert.equal(retired,3);
  assert.equal(disposed,1);
});

test('grass tint follows the surveyed material even when a node also contains paving', () => {
  const life = new AbortController();
  const surface = viewMaterials(T,new T.Scene(),undefined,life.signal);
  for (const name of ['Ground','Terrain']) {
    const lawn = material('Lawn'), pale = material('Pale paving'), dark = material('Dark paving');
    const mesh = new T.Mesh(new T.PlaneGeometry(),[lawn,pale,dark]);
    mesh.name = name;
    surface.apply(mesh,true);
    assert.equal(lawn.defines.LAB_SURFACE_GRASS,1);
    assert.equal(pale.defines.LAB_SURFACE_GRASS,undefined);
    assert.equal(dark.defines.LAB_SURFACE_GRASS,undefined);
  }
  life.abort();
});
