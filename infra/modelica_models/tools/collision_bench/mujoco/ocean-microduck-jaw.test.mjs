// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import test from 'node:test';
import {jawCalibration, principalInertia} from './ocean-microduck-jaw.mjs';

test('principal inertia retains a small off-axis rotation in a robot link', () => {
  const moments = [3.2e-4, 2.5e-4, 1.5e-4];
  const angle = 3e-7;
  const sine = Math.sin(angle);
  const cosine = Math.cos(angle);
  const [a, b, c] = moments;
  const tensor = [a, b*cosine**2 + c*sine**2, b*sine**2 + c*cosine**2, 0, 0, (b - c)*sine*cosine];
  const {quat, diaginertia} = principalInertia(tensor);
  const [w, x, y, z] = quat;

  assert(Math.abs(2*Math.atan2(x, w) - angle) < 1e-15);
  assert.equal(y, 0);
  assert.equal(z, 0);
  assert(diaginertia.every((value, i) => Math.abs(value - moments[i]) < 2e-19));
});

test('principal inertia rejects a non-positive moment', () => {
  assert.throws(() => principalInertia([1, 2, 0, 0, 0, 0]), /positive definite/);
});

test('the jaw fixture takes all sixteen inertias in plant body order', () => {
  const bodies = Array.from({length: 16}, (_, i) => ({
    mass: (i + 1) / 32,
    tensor: [i + 1, i + 2, i + 3, 0, 0, 0],
  }));
  const spatial = bodies.flatMap(({mass, tensor}) => {
    const matrix = Array(36).fill(0);
    for (let i = 0; i < 3; i++) {
      matrix[7 * i] = tensor[i];
      matrix[7 * (i + 3)] = mass;
    }
    return matrix;
  });
  const jaw = jawCalibration({position: [0, 0, 0], rotation: [1, 0, 0, 0, 1, 0, 0, 0, 1],
    axis: [0, 1, 0], armature: 0, spatial, range: [0, 0.6], gravity: [0, 0, -9.80665]});
  assert.deepEqual(jaw.bodies.map(({mass, tensor}) => ({mass, tensor})), bodies);
});
