import assert from 'node:assert/strict';
import test from 'node:test';
import * as THREE from 'three';
import { fluVector, updateFrameMatrices, cameraAttitude, drawPitchLadder } from '../runtime/flight_view.js';

for (const axis of ['x', 'z']) {
  test(`FLU body and camera mount rotate together in the ${axis}-forward scene`, () => {
    const convert = (v) => fluVector(THREE, v.toArray(), [], axis);
    const q = new THREE.Quaternion().setFromEuler(new THREE.Euler(0.51, -0.28, 0.67));
    const frame = { name: 'body', quaternion: [q.w, q.x, q.y, q.z], position: [10, -7, 13] };
    const matrix = new THREE.Matrix4();
    updateFrameMatrices([frame], new Map([['body', matrix]]), {}, axis);
    for (const v of [[1,0,0], [0,1,0], [0,0,1]]) {
      const body = new THREE.Vector3(...v);
      const expected = convert(body.clone().applyQuaternion(q).add(new THREE.Vector3(...frame.position)));
      assert.ok(convert(body).applyMatrix4(matrix).distanceTo(expected) < 1e-10);
    }
    assert.ok(Math.abs(matrix.determinant() - 1) < 1e-10);
  });
}

test('HUD zero-pitch line overlays a world-level ray at different attitudes and aspect ratios', () => {
  for (const [width, height, bank, pitch] of [[800, 400, .49, -.18], [400, 600, -.64, .26], [600, 500, 0, 0]]) {
    const camera = new THREE.PerspectiveCamera(65, width / height, .1, 1000);
    camera.rotation.set(pitch, .84, -bank, 'YXZ');
    const attitude = cameraAttitude(camera);
    const ctx = {
      save() {}, restore() {}, translate() {}, rotate(a) { this.rotation = a; },
      beginPath() {}, moveTo(x,y) { if (this.lineWidth === 2) this.horizonY = y; },
      lineTo() {}, stroke() {}, fillText() {},
    };
    drawPitchLadder(ctx, width, height, camera, attitude.roll, attitude.pitch, 'white', 'grey');
    const direction = camera.getWorldDirection(new THREE.Vector3());
    direction.y = 0;
    for (const yaw of [-.19, .15]) {
      const ndc = direction.clone().applyAxisAngle(new THREE.Vector3(0,1,0), yaw).multiplyScalar(100).project(camera);
      const x = ndc.x * width / 2, y = -ndc.y * height / 2;
      const normalProjection = -x * Math.sin(ctx.rotation) + y * Math.cos(ctx.rotation);
      assert.ok(Math.abs(normalProjection - ctx.horizonY) < 1e-9);
    }
  }
});
