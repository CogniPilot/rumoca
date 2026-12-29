import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {join} from 'node:path';
import test from 'node:test';
import {pathToFileURL} from 'node:url';
import {parseArgs} from 'node:util';
import {buildScene} from '../build-weather-runtime.mjs';
import {writeSurface} from '../viewer/modelica-earth.mjs';
import {reflective} from '../viewer/generated/scene-projections.mjs';
import {addSpawnedModel} from '../viewer/model-spawn.mjs';
import {createRayGeometryBuffers, createRayScene as rayScene, rayObjectFrame, raySections, rayTriangleHierarchy, triangleWidth} from '../viewer/modelica-ray-scene.mjs';
import * as T from '../viewer/vendor/three.module.mjs';

const {values} = parseArgs({options: {scene: {type: 'string'}}});
const sceneFolder = buildScene(values.scene);
const {default:initialize, RayHierarchy} = await import(pathToFileURL(join(sceneFolder,'rumoca_scene.js')));
await initialize({module_or_path:await readFile(join(sceneFolder,'rumoca_scene_bg.wasm'))});
const createRayScene = (...args) => rayScene(RayHierarchy,...args);

const rayObjectBounds = objects => rayObjectFrame(RayHierarchy,objects,new T.PerspectiveCamera()).bounds;

function triangle() {
  const geometry = new T.BufferGeometry();
  geometry.setAttribute('position', new T.Float32BufferAttribute([0, 0, 0, 1, 0, 0, 0, 1, 0], 3));
  return new T.Mesh(geometry, new T.MeshBasicMaterial());
}

test('ray spray uses the visible camera layers without consuming the opaque triangle budget', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const spray = triangle(), hull = triangle(), hidden = triangle();
  spray.userData.waterSpray = hidden.userData.waterSpray = true;
  hidden.layers.set(2);
  scene.add(spray, hidden, hull);
  const cache = createRayScene(1, () => 0);
  const parcels = [];
  const capture = cache.capture(scene, camera, parcels);
  assert.deepEqual(parcels, [spray]);
  assert.equal(capture.count, 1);
  assert.equal(capture.objects[0].mesh, hull);
  spray.visible = false;
  camera.layers.enable(2);
  cache.capture(scene, camera, parcels);
  assert.deepEqual(parcels, [hidden]);
});

test('ray scene reuses local geometry while camera and mesh poses move', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const cache = createRayScene(20, () => 0);
  for (let i = 0; i < 12; i++) {
    const mesh = triangle();
    mesh.position.x = i;
    scene.add(mesh);
  }
  const first = cache.capture(scene, camera);
  const chunks = first.objects.map(({chunk}) => chunk);
  camera.position.x = 20;
  camera.updateMatrixWorld();
  scene.children[0].position.x = -7;
  scene.children[0].scale.x = -2;
  const moved = cache.capture(scene, camera);
  assert.deepEqual(moved.objects.map(({chunk}) => chunk), chunks);
  assert(moved.objects.every(({chunk}) => !chunk.changed && chunk.hierarchy.nodes[4] === 1));
  assert.equal(moved.count, 12);
  const top = rayTriangleHierarchy(RayHierarchy,rayObjectBounds(moved.objects), 1);
  assert(Math.abs(top.nodes[0] + 9) < .0001);
  assert(Math.abs(top.nodes[4] - 12) < .0001);
});

test('ray buffers retain hidden and reordered geometry and update only changed chunks', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const cache = createRayScene(4, () => 0);
  const first = triangle(), second = triangle(), third = triangle(), fourth = triangle();
  scene.add(first, second, third);
  const writes = [];
  const upload = createRayGeometryBuffers(
    (binding, data) => writes.push([binding, data.length]),
    (binding, offset, data) => writes.push([binding, offset, data.length, data[0]]));
  const objects = () => cache.capture(scene,camera).objects;
  upload(objects());
  assert.deepEqual(writes.splice(0), [[1,24],[2,72]]);
  first.visible = false;
  upload(objects().reverse());
  first.visible = true;
  upload(objects());
  assert.deepEqual(writes, []);
  scene.add(fourth);
  upload(objects());
  assert.deepEqual(writes.splice(0), [[1,24,8,0],[2,72,24,0]]);
  const position = second.geometry.getAttribute('position');
  position.setX(0, -2);
  position.needsUpdate = true;
  upload(objects());
  assert.deepEqual(writes, [[1,8,8,-2],[2,24,24,-2]]);
});

test('split meshes keep local traversal ranges and the original triangle offsets while moving', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const mesh = new T.Mesh(new T.BoxGeometry(2,2,2,4,4,4), new T.MeshStandardMaterial());
  const detail = triangle();
  detail.position.x = 10;
  scene.add(mesh, detail);
  const cache = createRayScene(1000, () => 0, 1000, 4, 8);
  const {objects} = cache.capture(scene,camera);
  const sections = raySections(objects);
  const frame = rayObjectFrame(RayHierarchy,objects,camera,camera.position);
  const boxes = RayHierarchy.section_bounds(frame.rows,sections);
  const tree = rayTriangleHierarchy(RayHierarchy,boxes,1,[0,0,0]);
  assert(tree.order.length > objects.length);
  const materials = new Float32Array(objects.length*48);
  materials[32] = 12;
  materials[33] = 73;
  materials[48+33] = 500;
  const packed = tree.tree.arrange(materials,sections);
  let faces = 0;
  for (let i=0; i<tree.order.length; i++) {
    const at = i*48;
    if (packed[at+33] === 500) {
      assert.equal(packed[at+34],1);
      continue;
    }
    assert.equal(packed[at+33],73);
    const first = packed[at+32]-12, length = packed[at+34];
    const nodes = objects[0].chunk.hierarchy.nodes;
    assert(length > 0 && length <= 8);
    for (let j=first; j<first+length; j++) {
      const count = nodes[j*8+7];
      if (count > 0) faces += count;
      else assert(nodes[j*8+3] <= length);
    }
  }
  assert.equal(faces,mesh.geometry.getIndex().count/3);
  mesh.position.x = -25;
  const moved = rayObjectFrame(RayHierarchy, cache.capture(scene,camera).objects, camera, camera.position);
  const refitted = tree.tree.refit(RayHierarchy.section_bounds(moved.rows,sections));
  assert(Math.abs(refitted[0]+26)<.001 && Math.abs(refitted[4]-11)<.001);
  assert.throws(() => tree.tree.arrange(materials,sections.slice(1)));
  assert.throws(() => RayHierarchy.section_bounds(moved.rows,sections.slice(1)));
});

test('ray scene refits deformed meshes and respects visibility and the triangle limit', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const cache = createRayScene(1, () => 0);
  const first = triangle(), second = triangle();
  second.position.x = 4;
  scene.add(first, second);
  const original = cache.capture(scene, camera).objects[0].chunk;
  const positions = first.geometry.getAttribute('position');
  positions.setX(1, 3);
  positions.needsUpdate = true;
  const modified = cache.capture(scene, camera).objects[0].chunk;
  assert.equal(modified, original);
  assert(modified.changed);
  assert.equal(modified.hierarchy.nodes[4], 3);
  first.visible = false;
  const replaced = cache.capture(scene, camera);
  assert.equal(replaced.count, 1);
  assert.equal(replaced.objects[0].mesh, second);
  second.visible = false;
  assert.equal(cache.capture(scene, camera).count, 0);
  first.visible = true;
  assert.equal(cache.capture(scene, camera).objects[0].chunk, original);
});

test('ray scene admits four late-spawned models even when scenery fills its budget', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const cache = createRayScene(8, () => 0, 4);
  for (let i = 0; i < 8; i++) {
    const mesh = triangle();
    mesh.position.x = i + 1;
    scene.add(mesh);
  }
  const scenery = cache.capture(scene, camera).objects.map(({mesh}) => mesh);
  assert.equal(scenery.length, 4);
  const racers = Array.from({length: 4}, (_, index) => {
    const root = new T.Group(), hull = triangle(), wire = triangle();
    root.position.x = 20 + index;
    addSpawnedModel(scene, root);
    wire.userData.spawnWire = true;
    hull.add(wire);
    root.add(hull);
    return hull;
  });
  const captured = cache.capture(scene, camera);
  assert.equal(captured.count, 8);
  assert.deepEqual(captured.objects.map(({mesh}) => mesh), [...racers, ...scenery]);
  assert.equal(cache.capture(scene, camera).objects[0].chunk, captured.objects[0].chunk);
});

test('cloned models retain all placements even at the geometry limit', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const lead = new T.Group();
  lead.add(triangle());
  const bodies = [lead, lead.clone(), lead.clone(), lead.clone()];
  for (const [i,body] of bodies.entries()) {
    body.position.x = i * 10;
    addSpawnedModel(scene, body);
  }
  const equipment = new T.Group();
  equipment.add(triangle());
  addSpawnedModel(scene, equipment);
  scene.add(triangle());
  const view = createRayScene(2, () => 0, 1);
  const {objects, count} = view.capture(scene, camera);
  assert.equal(count, 2);
  assert.deepEqual(objects.map(o => o.mesh.parent), [lead, equipment, ...bodies.slice(1)]);
  const copies = objects.filter(o => o.mesh.parent !== equipment);
  assert(copies.every(o => o.chunk === copies[0].chunk));
  const bounds = rayObjectBounds(copies);
  for (let i = 0; i < copies.length; i++) assert(Math.abs(bounds[i*triangleWidth] - 10*i) < .001);
  const positions = lead.children[0].geometry.getAttribute('position');
  positions.setX(1, 2);
  positions.needsUpdate = true;
  assert(view.capture(scene, camera).objects[0].chunk.changed);
});

test('a cloned model with a different finish gets a separate material record', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const lead = triangle(), second = lead.clone();
  second.material = new T.MeshBasicMaterial({color:0xff0000});
  addSpawnedModel(scene,lead);
  addSpawnedModel(scene,second);
  const {objects,count} = createRayScene(2, () => 0).capture(scene,camera);
  assert.equal(count,2);
  assert.notEqual(objects[0].chunk,objects[1].chunk);
  assert.equal(objects[1].chunk.data[13],0);
});

test('moving equipment refits placements without rebuilding local triangles', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const geometry = new T.BoxGeometry(2,2,2,2,2,2);
  const faces = geometry.index.count / 3;
  const batch = new T.InstancedMesh(geometry, new T.MeshBasicMaterial(), 3);
  batch.instanceMatrix.setUsage(T.DynamicDrawUsage);
  for (let i=0; i<3; i++) batch.setMatrixAt(i,new T.Matrix4().makeTranslation(5*i,0,0));
  addSpawnedModel(scene,batch);
  const cache = createRayScene(faces,()=>0);
  const first = cache.capture(scene,camera);
  assert.equal(first.objects.length,3);
  const tree = rayTriangleHierarchy(RayHierarchy,rayObjectBounds(first.objects),1,[0,0,0]);
  batch.setMatrixAt(2,new T.Matrix4().makeTranslation(20,0,0));
  batch.instanceMatrix.needsUpdate = true;
  const moved = cache.capture(scene,camera);
  assert.equal(moved.count,faces);
  assert.equal(moved.objects[2].chunk,first.objects[0].chunk);
  assert(!moved.objects[2].chunk.changed);
  const refit = tree.tree.refit(rayObjectBounds(moved.objects));
  assert(Math.abs(refit[4]-21)<.0001);
  tree.tree.free();
});

test('ray scene keeps transparent decals and model-owned surface prints separate', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const mesh = triangle();
  const uv = new T.Float32BufferAttribute([0, 0, 1, 0, 0, 1], 2);
  mesh.geometry.setAttribute('uv', uv);
  mesh.material.map = new T.Texture();
  mesh.material.transparent = true;
  const print = {map: new T.Texture(), uv: [.1, .2, .3, .4]};
  mesh.material.userData.surfaceAppearance = {print};
  scene.add(mesh);
  const cache = createRayScene(1, map => map === mesh.material.map ? 1 : map === print.map ? 2 : 0);
  const [object] = cache.capture(scene, camera).objects;
  assert(object.chunk.data[3] > 0);
  assert.equal(object.chunk.data[23], 1);
  assert.equal(object.chunk.data[7], 1);
  assert.equal(object.printLayer, 2);
  assert.deepEqual(object.printRegion, print.uv);
  mesh.material.userData.surfaceAppearance = undefined;
  const [withoutPrint] = cache.capture(scene, camera).objects;
  assert.equal(withoutPrint.printLayer, 0);
  assert.equal(withoutPrint.chunk, object.chunk);
  assert.equal(withoutPrint.chunk.changed, false);
  mesh.material.opacity = .25;
  const [translucent] = cache.capture(scene, camera).objects;
  assert.equal(translucent.chunk.data[23], .25);
  assert(translucent.chunk.changed);
});

test('dense scenery details leave budget for world silhouettes', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const stones = triangle(), palm = triangle(), canopy = triangle();
  stones.userData.sceneryDetail = true;
  palm.position.x = 10;
  canopy.position.x = 12;
  scene.add(stones, palm, canopy);
  const cache = createRayScene(3, () => 0, 2);
  assert.deepEqual(cache.capture(scene, camera).objects.map(({mesh}) => mesh), [palm, canopy]);
});

test('skinned geometry uses the animated pose and refits the ray hierarchy', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const {geometry, material} = triangle();
  geometry.setAttribute('skinIndex', new T.Uint16BufferAttribute(new Uint16Array(12), 4));
  geometry.setAttribute('skinWeight', new T.Float32BufferAttribute([1, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0], 4));
  const skin = new T.SkinnedMesh(geometry, material);
  const bone = new T.Bone();
  skin.add(bone);
  scene.add(skin);
  skin.bind(new T.Skeleton([bone]));
  bone.scale.setScalar(.01);
  const view = createRayScene(1, () => 0);
  const [{chunk}] = view.capture(scene, camera).objects;
  assert(Math.abs(chunk.hierarchy.nodes[4] - .01) < 1e-7);
  assert.equal(geometry.getAttribute('position').getX(1), 1);
  bone.position.x = 2;
  const next = view.capture(scene, camera).objects[0].chunk;
  assert.equal(next, chunk);
  assert(next.changed);
  assert(Math.abs(next.hierarchy.nodes[4] - 2.01) < 1e-7);
});

test('static instances share their ray geometry budget while retaining placement and tint', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const geometry = new T.BoxGeometry(2, 2, 2, 2, 2, 2);
  const triangles = geometry.getIndex().count / 3;
  const rock = new T.InstancedMesh(geometry, new T.MeshBasicMaterial(), 3);
  for (let i = 0; i < rock.count; i++) {
    rock.setMatrixAt(i, new T.Matrix4().makeTranslation(5 * i, i, -i));
    rock.setColorAt(i, new T.Color(i / 2, .5, .75));
  }
  scene.add(rock);
  const {objects, count} = createRayScene(triangles, () => 0).capture(scene, camera);
  assert.equal(count, triangles);
  assert.equal(objects.length, 3);
  assert(objects.every(object => object.chunk === objects[0].chunk));
  assert.deepEqual(objects[2].instanceTint, [1, .5, .75]);
  const bounds = rayObjectBounds(objects);
  assert(Math.abs(bounds[48] - 9) < .0001);
  assert(Math.abs(bounds[52] - 11) < .0001);
  const cache = createRayScene(triangles, () => 0);
  const first = cache.capture(scene, camera).objects;
  assert.equal(cache.capture(scene, camera).objects[2], first[2]);
  assert.deepEqual(rayObjectBounds(cache.capture(scene, camera).objects), rayObjectBounds(first));
  assert.equal(rayObjectBounds(first)[58], -2);
  geometry.getAttribute('position').setX(0, 2);
  geometry.getAttribute('position').needsUpdate = true;
  cache.capture(scene, camera);
  const moved = rayObjectBounds(cache.capture(scene, camera).objects);
  assert(moved[52] > 11.9);
});

test('instrument tiles and camera-relative transforms follow a moving camera', () => {
  const camera = new T.PerspectiveCamera(90, 1, .1, 20);
  const scene = new T.Scene(), mesh = triangle();
  mesh.userData.instrument = true;
  mesh.position.set(1e7 + .125, 0, -2);
  scene.add(mesh);
  const {objects} = createRayScene(1, () => 0).capture(scene, camera);
  camera.position.x = 1e7;
  camera.updateMatrixWorld();
  const sample = () => rayObjectFrame(RayHierarchy, objects, camera, camera.position, 64, 64);
  const frame = sample();
  assert.equal(frame.matrices[12], .125);
  assert.equal(frame.matrices.length, 32);
  assert.deepEqual([...frame.sampling], [2/64, 2/64, 8]);
  assert.equal(frame.coverage[3*8+5], 1);
  camera.position.z = -4;
  camera.updateMatrixWorld();
  assert(sample().coverage.every(value => value === 0));
  for (const x of [0, 1e7+20]) {
    camera.position.set(x,0,0);
    camera.updateMatrixWorld();
    assert(sample().coverage.every(value => value === 0));
  }
});

test('thin drawable coverage follows the projected path and clips behind the camera', () => {
  const camera = new T.PerspectiveCamera(90, 1, .1, 20);
  camera.updateMatrixWorld();
  const scene = new T.Scene(), mesh = triangle();
  scene.add(mesh);
  mesh.userData.coveragePath = new Float32Array([-.5, 0, -1, .5, 0, -1]);
  const {objects} = createRayScene(1, () => 0).capture(scene, camera);
  const sample = () => rayObjectFrame(RayHierarchy, objects, camera, null, 64, 64).coverage;
  const tiles = sample();
  assert.equal(tiles[3 * 8 + 4], 1);
  assert.equal(tiles[4 * 8 + 4], 1);
  assert.equal(tiles[2 * 8 + 4], 0);
  mesh.position.z = 2;
  mesh.updateMatrixWorld();
  assert(sample().every(value => value === 0));
});

test('ray frame clips each path at the near plane without joining separate drawables', () => {
  const camera = new T.PerspectiveCamera(90, 1, .25, 20);
  const scene = new T.Scene(), a = triangle(), b = triangle();
  scene.add(a,b);
  const front = [0,0,-1], back = [.1875,0,.5];
  a.userData.coveragePath = new Float32Array([...front,...back]);
  b.userData.coveragePath = new Float32Array([-.8,.8,-1, -.7,.7,-1]);
  const {objects} = createRayScene(2, () => 0).capture(scene, camera);
  const sample = () => rayObjectFrame(RayHierarchy, objects, camera, null, 64, 64);
  const {coverage, matrices} = sample();
  assert.equal(RayHierarchy.coverage_tile(), 8);
  assert(coverage instanceof Uint32Array);
  assert.equal(coverage.buffer, matrices.buffer);
  assert.equal(coverage[0], 1);
  assert.equal(coverage[2*8+2], 0); // No diagonal between the two paths.
  assert.deepEqual([...coverage.slice(3*8,4*8)], [0,0,0,1,1,1,0,0]);
  a.userData.coveragePath.set([...back,...front]);
  assert.deepEqual(sample().coverage, coverage);
  const resized = rayObjectFrame(RayHierarchy, objects, camera, null, 65, 47);
  assert.equal(resized.coverage.length, 9 * 6);
  assert.equal(resized.sampling[2], 9);
});

test('nearby dense details leave room for distant shared instances', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const material = new T.MeshBasicMaterial();
  const detailed = new T.Mesh(new T.BoxGeometry(2, 2, 2, 4, 4, 4), material);
  const geometry = new T.BoxGeometry(2, 2, 2, 2, 2, 2);
  const stones = new T.InstancedMesh(geometry, material, 100);
  stones.userData.sceneryDetail = true;
  stones.position.x = 50;
  scene.add(detailed, stones);
  const faces = geometry.getIndex().count / 3;
  const sceneryBudget = faces + 12;
  const {objects, count} = createRayScene(2 * sceneryBudget, () => 0, sceneryBudget).capture(scene, camera);
  assert.equal(count, sceneryBudget);
  assert.equal(objects.filter(({mesh}) => mesh === stones).length, 100);
  assert.equal(objects.find(({mesh}) => mesh === detailed).chunk.data.length, 12 * triangleWidth);
});

test('ray glass keeps indexed smooth normals, UVs and thin transmissive material in 24 floats', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera(), mesh = triangle();
  const cache = createRayScene(20, () => 0);
  mesh.material = new T.MeshStandardMaterial({transparent:true, opacity:.085, roughness:.12});
  mesh.geometry.setIndex([2,0,1]);
  const normals = new T.Float32BufferAttribute([0,0,-1, 1,0,0, 0,0,1], 3);
  mesh.geometry.setAttribute('normal', normals);
  mesh.geometry.setAttribute('uv',new T.Float32BufferAttribute([0,0, 1,0, 0,1],2));
  scene.add(mesh);
  const {chunk} = cache.capture(scene,camera).objects[0];
  assert.equal(chunk.data.length,24);
  assert.equal(chunk.data[11],-(1+2048+4096*2048));
  assert.equal(chunk.data[15],2**24);
  assert.equal(chunk.data[22],1+4095+4096*2048);
  assert.deepEqual([...chunk.data.slice(16,22)],[0,1, 0,0, 1,0]);
  assert.equal(chunk.data[23],Math.fround(.085));
  assert.equal(cache.capture(scene,camera).objects[0].chunk.changed,false);
  normals.setXYZ(2,0,-1,0);
  normals.needsUpdate = true;
  assert.equal(cache.capture(scene,camera).objects[0].chunk.data[11],-2049);
  mesh.material.roughness = .9;
  const matte = cache.capture(scene,camera).objects[0].chunk.data;
  assert.deepEqual([matte[11],matte[15],matte[22]],[0,0,0]);
  mesh.material = new T.MeshBasicMaterial();
  assert.equal(cache.capture(scene,camera).objects[0].chunk.data[15],-1);
});

test('finish factors bracket emission without overwriting the lamp color or instance tint', () => {
  const row = new Float32Array([1,.5,.25,0, .75,.5,.25,0]);
  const emissive={r:.75,g:.5,b:.25};
  writeSurface(row,4,{metalness:.75,roughness:.25,emissive});
  assert.deepEqual([...row],[1,.5,.25,.75, .75,.5,.25,.25]);
  writeSurface(row,4,{emissive});
  assert.deepEqual([...row],[1,.5,.25,0, .75,.5,.25,-1]);
});

test('the Modelica material selects the same glazing and metal on both paths', () => {
  assert.equal(reflective({metalness:.54}), false);
  assert.equal(reflective({metalness:.541}), true);
  assert.equal(reflective({roughness:.1}), false);
  assert.equal(reflective({transparent:true,roughness:.229}), true);
  assert.equal(reflective({transparent:true,roughness:.23}), false);
});

test('selection cache observes material visibility and clipped group draw ranges', () => {
  const camera = new T.PerspectiveCamera(), scene = new T.Scene(), view = createRayScene(3, () => 0);
  const geometry = new T.BoxGeometry(2,2,2);
  const materials = geometry.groups.map(() => new T.MeshBasicMaterial());
  const mesh = new T.Mesh(geometry, materials);
  scene.add(mesh);
  const capture = () => view.capture(scene,camera);
  const spans = () => capture().objects.map(({chunk}) => [chunk.start,chunk.end,chunk.data.length / triangleWidth]);
  assert.deepEqual(spans(), [[0,6,2],[6,12,1]]);
  assert(capture().objects.every(({chunk}) => !chunk.changed));
  materials[0].visible = false;
  materials[1].opacity = .0049;
  materials[2].opacity = .005;
  assert.deepEqual(spans(), [[12,18,2],[18,24,1]]);
  geometry.setDrawRange(15, 6);
  assert.deepEqual(spans(), [[15,18,1],[18,21,1]]);
  materials[3].visible = false;
  assert.equal(capture().count,1);
});

test('expanded instances transform indexed interleaved positions and retain normalized vertex colors', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera(), geometry = new T.BufferGeometry();
  const stream = new T.InterleavedBuffer(new Float32Array([7,0,0,0, 7,1,0,0, 7,0,1,0]),4);
  geometry.setAttribute('position',new T.InterleavedBufferAttribute(stream,3,1));
  const rgba = new T.Uint8BufferAttribute([255,0,0,255, 0,255,0,255, 0,0,255,255],4,true);
  geometry.setAttribute('color',rgba);
  geometry.setIndex([2,0,1]);
  const mesh = new T.InstancedMesh(geometry,new T.MeshBasicMaterial({vertexColors:true}),3);
  for (let i=0; i<3; i++) {
    mesh.setMatrixAt(i,new T.Matrix4().makeTranslation(i*10,1,2));
    mesh.setColorAt(i,new T.Color(.75,.5,.25));
  }
  scene.add(mesh);
  const view = createRayScene(2,()=>0);
  const {objects,count} = view.capture(scene,camera);
  assert.equal(count,2);
  assert.equal(objects.length,1);
  const {chunk} = objects[0];
  assert.deepEqual([...chunk.data.slice(24,27)],[10,2,2]);
  assert.deepEqual([...chunk.data.slice(12,15)],[.25,Math.fround(1/6),Math.fround(1/12)]);
  assert(!view.capture(scene,camera).objects[0].chunk.changed);
  mesh.setMatrixAt(1,new T.Matrix4().makeTranslation(9,0,0));
  mesh.instanceMatrix.needsUpdate = true;
  geometry.getAttribute('position').setX(2, 3);
  stream.needsUpdate = true;
  assert.equal(view.capture(scene,camera).objects[0].chunk,chunk);
  assert.deepEqual([...chunk.data.slice(24,27)],[12,1,0]);
});
