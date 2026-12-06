// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import test from 'node:test';
import {principalInertia} from './ocean-microduck-jaw.mjs';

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
