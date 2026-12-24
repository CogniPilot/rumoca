import assert from 'node:assert/strict';
import test from 'node:test';
import {collectRayTriangles, rayTriangleHierarchy, refitRayHierarchy} from '../viewer/modelica-ray-scene.mjs';
import * as T from '../viewer/vendor/three.module.mjs';

test('ray snapshots keep triangle identity when the camera changes sides', () => {
  const scene = new T.Scene(), camera = new T.PerspectiveCamera();
  const material = new T.MeshBasicMaterial();
  const geometry = new T.BufferGeometry();
  geometry.setAttribute('position', new T.Float32BufferAttribute([0, 0, 0, 1, 0, 0, 0, 1, 0], 3));
  for (let i = 0; i < 12; i++) {
    const mesh = new T.Mesh(geometry, material);
    mesh.position.x = i;
    scene.add(mesh);
  }
  const ordering = {ranks: new WeakMap(), next: 0};
  const capture = () => {
    camera.updateMatrixWorld();
    return collectRayTriangles(scene, camera, 20, () => 0, ordering);
  };
  const first = capture(), hierarchy = rayTriangleHierarchy(first.triangles);
  camera.position.x = 20;
  const second = capture();
  assert.equal(second.layout, first.layout);
  assert.deepEqual(second.triangles, first.triangles);
  assert.equal(hierarchy.nodes[0], 0);
  assert.equal(hierarchy.nodes[4], 12);

  scene.children[0].position.x = -7;
  const moved = capture();
  assert.equal(moved.layout, first.layout);
  refitRayHierarchy(hierarchy.nodes, hierarchy.order, moved.triangles);
  assert.equal(hierarchy.nodes[0], -7);
  assert.equal(hierarchy.nodes[4], 12);
});
