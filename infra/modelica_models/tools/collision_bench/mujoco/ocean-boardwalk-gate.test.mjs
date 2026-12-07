// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import test from 'node:test';
import {verificationTicks, verifyParity, verifyRetainedSpeed, verifySpeed} from './ocean-boardwalk-gate.mjs';

function check({acceleration = 0, contactCount = 1, fall = null, laterContactMismatch = false} = {}) {
  const initial = {positionMeters: 0, rotationMatrix: 0};
  const delta = {trunkMeters: 0, trunkRotationRad: 0, maxHingeRad: 0, jawRad: 0, maxLinearMps: 0,
    maxAngularRadps: 0, maxHingeRadps: 0, maxLinearAcceleration: 0, maxAngularAcceleration: 0,
    maxHingeAcceleration: acceleration, maxSoleForceN: 0, contacts: [1, contactCount]};
  const trace = {maxTrunkMeters: 0, maxTrunkRotationRad: 0, maxHingeRad: 0, maxJawRad: 0,
    firstContactMismatchTick: null, rumocaFallTick: null, mujocoFallTick: fall, rumocaSolverFailureTick: null};
  const walk = {forwardMeters: 0.3, contactTicks: 10};
  const subsequentSteps = laterContactMismatch ? [{delta: {...delta, contacts: [1, 0]}, converged: true}] : [];
  return verifyParity(initial, [{tick: 0, delta, rumoca: {solverConverged: true}, subsequentSteps}], trace, trace,
    {ticks: verificationTicks, rumoca: walk, mujoco: walk});
}

const quick = {physicsMs: 1, controlMs: 0.1};
const slow = {physicsMs: 2, controlMs: 0.1};
const win = {rumoca: quick, mujoco: slow};
const loss = {rumoca: slow, mujoco: quick};

test('requires solver and trajectory agreement before checking speed', () => {
  const parity = check({acceleration: 2, contactCount: 2, fall: 14});
  assert.equal(parity.status, 'failed');
  assert(parity.failures.some(item => item.name.endsWith('maxHingeAcceleration')));
  assert(parity.failures.some(item => item.name.endsWith('active contact count')));
  assert(parity.failures.some(item => item.name.endsWith('mujocoFallTick')));
  assert.deepEqual(verifySpeed(parity, Array(8).fill(win)), {status: 'blocked-by-parity'});
  const laterMismatch = check({laterContactMismatch: true});
  assert.deepEqual(laterMismatch.failures, [{name: 'probe tick 0 substep 2 active contact count', actual: 1, expected: 0}]);
});

test('requires a consistent win in physics and total time across eight paired trials', () => {
  const parity = check();
  assert.equal(parity.status, 'passed');
  assert.equal(verifySpeed(parity, Array(7).fill(win)).status, 'insufficient-pairs');
  const faster = verifySpeed(parity, [...Array(7).fill(win), loss]);
  assert.equal(faster.status, 'passed');
  assert.equal(faster.physics.pValue, 9 / 256);
  assert.equal(verifySpeed(parity, [...Array(6).fill(win), loss, loss]).status, 'failed');
  const slowFullTick = {rumoca: {physicsMs: 1, controlMs: 4}, mujoco: slow};
  assert.equal(verifySpeed(parity, Array(8).fill(slowFullTick)).status, 'failed');
});

test('retains the winning build on paired physics and complete control ticks', () => {
  const pair = (candidate, baseline) => ({candidate, baseline});
  const same = pair(quick, quick);
  assert.equal(verifyRetainedSpeed(Array(8).fill(same)).status, 'passed');
  assert.equal(verifyRetainedSpeed(Array(8).fill(pair(quick, slow))).status, 'passed');
  assert.equal(verifyRetainedSpeed(Array(7).fill(same)).status, 'insufficient-pairs');
  const slowerPhysics = pair({physicsMs: 1.1, controlMs: 0}, quick);
  const slowerControl = pair({physicsMs: 1, controlMs: 1}, quick);
  for (const regression of [slowerPhysics, slowerControl]) {
    assert.equal(verifyRetainedSpeed([...Array(7).fill(regression), same]).status, 'regressed');
  }
  for (const invalid of [NaN, Infinity, -1, 0]) {
    const broken = {physicsMs: invalid, controlMs: 0.1};
    assert.equal(verifySpeed(check(), Array(8).fill({rumoca: quick, mujoco: broken})).status, 'invalid-timing');
    assert.equal(verifyRetainedSpeed(Array(8).fill(pair(broken, slow))).status, 'invalid-timing');
  }
});

test('large samples retain the binomial tail when every physics trial loses', () => {
  const samples = Array(1100).fill(loss);
  assert.equal(verifySpeed(check(), samples).status, 'failed');
  const sameConfiguration = Array(1100).fill({candidate: slow, baseline: quick});
  assert.equal(verifyRetainedSpeed(sameConfiguration).status, 'regressed');
});
