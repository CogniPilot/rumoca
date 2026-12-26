import assert from 'node:assert/strict';
import test from 'node:test';
import {addSpawnedModel} from '../viewer/model-spawn.mjs';
import {rayCoverageTiles} from '../viewer/modelica-ray-sampling.mjs';
import {createRayScene, rayObjectBounds, rayTriangleHierarchy, triangleWidth} from '../viewer/modelica-ray-scene.mjs';
import * as T from '../viewer/vendor/three.module.mjs';

function triangle() {
  const geometry = new T.BufferGeometry();
  geometry.setAttribute('position', new T.Float32BufferAttribute([0, 0, 0, 1, 0, 0, 0, 1, 0], 3));
  return new T.Mesh(geometry, new T.MeshBasicMaterial());
}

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
  const top = rayTriangleHierarchy(rayObjectBounds(moved.objects), 1);
  assert(Math.abs(top.nodes[0] + 9) < .0001);
  assert(Math.abs(top.nodes[4] - 12) < .0001);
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

test('thin drawable coverage follows the projected path and clips behind the camera', () => {
  const camera = new T.PerspectiveCamera(90, 1, .1, 20);
  camera.updateMatrixWorld();
  const mesh = triangle();
  mesh.userData.coveragePath = new Float32Array([-.5, 0, -1, .5, 0, -1]);
  const sampleTiles = rayCoverageTiles();
  const tiles = sampleTiles([{mesh}], camera, 64, 64);
  assert.equal(tiles[3 * 8 + 4], 1);
  assert.equal(tiles[4 * 8 + 4], 1);
  assert.equal(tiles[2 * 8 + 4], 0);
  mesh.position.z = 2;
  mesh.updateMatrixWorld();
  assert(sampleTiles([{mesh}], camera, 64, 64).every(value => value === 0));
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
