import assert from 'node:assert/strict';
import test from 'node:test';
import {createRayScene, rayObjectBounds, rayTriangleHierarchy} from '../viewer/modelica-ray-scene.mjs';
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
