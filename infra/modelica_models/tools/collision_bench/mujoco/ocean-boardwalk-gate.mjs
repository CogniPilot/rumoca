// SPDX-License-Identifier: Apache-2.0

export const verificationTicks = 279;

// Regression limits for agreement with the reference, expressed in SI units.
// For solver fidelity evaluate the same input state and warm start, before
// small edge-contact differences accumulate in a closed-loop trajectory.
const oneStep = {
  trunkMeters: 1e-6, trunkRotationRad: 1e-5, maxHingeRad: 1e-5, jawRad: 1e-5,
  maxLinearMps: 1e-4, maxAngularRadps: 1e-3, maxHingeRadps: 1e-3,
  maxLinearAcceleration: 1e-2, maxAngularAcceleration: 1e-1, maxHingeAcceleration: 1e-1,
  maxSoleForceN: 1e-2,
};
const trajectory = {
  maxTrunkMeters: 0.01, maxTrunkRotationRad: 0.05, maxHingeRad: 0.05, maxJawRad: 0.01,
};

export function verifyParity(initial, probes, closedLoop, sharedPositionTargets, coverage) {
  const failures = [];
  function atMost(name, actual, limit) {
    if (!Number.isFinite(actual) || actual > limit) failures.push({name, actual, limit});
  }
  function same(name, actual, expected) {
    if (actual !== expected) failures.push({name, actual, expected});
  }
  atMost('initial body position in metres', initial.positionMeters, 1e-9);
  atMost('initial body rotation matrix', initial.rotationMatrix, 1e-9);
  for (const {tick, delta, rumoca} of probes) {
    for (const [name, limit] of Object.entries(oneStep)) atMost(`probe tick ${tick} ${name}`, delta[name], limit);
    same(`probe tick ${tick} active contact count`, ...delta.contacts);
    same(`probe tick ${tick} converged`, rumoca.solverConverged, true);
  }
  for (const [label, trace] of Object.entries({closedLoop, sharedPositionTargets})) {
    for (const [name, limit] of Object.entries(trajectory)) atMost(`${label} ${name}`, trace[name], limit);
    for (const name of ['firstContactMismatchTick', 'rumocaFallTick', 'mujocoFallTick', 'rumocaSolverFailureTick']) {
      same(`${label} ${name}`, trace[name], null);
    }
  }
  same('sample covers the full walking horizon', coverage.ticks >= verificationTicks, true);
  same('same-state set includes loaded contact', probes.some(probe => probe.delta.contacts.every(count => count > 0)), true);
  for (const engine of ['rumoca', 'mujoco']) {
    same(`${engine} progresses 0.2 m forward`, coverage[engine].forwardMeters >= 0.2, true);
    same(`${engine} exercised active contact`, coverage[engine].contactTicks > 0, true);
  }
  return {status: failures.length ? 'failed' : 'passed', failures, thresholds: {oneStep, trajectory}};
}

// Exact one-sided sign test on paired trial times. Equal durations are ties;
// use full runs as the independent unit, not the correlated ticks within each.
function pairedConfidence(ratios) {
  const comparable = ratios.filter(ratio => ratio !== 1).length;
  const faster = ratios.filter(ratio => ratio < 1).length;
  let probability = 2 ** -comparable;
  let p = probability;
  for (let i = 1; i <= comparable - faster; i++) {
    probability *= (comparable - i + 1) / i;
    p += probability;
  }
  return {faster, comparable, pValue: Math.min(1, p)};
}

export function verifySpeed(parity, samples) {
  if (parity.status !== 'passed') return {status: 'blocked-by-parity'};
  if (samples.length < 8) return {status: 'insufficient-pairs'};
  const physics = pairedConfidence(samples.map(({rumoca, mujoco}) => rumoca.physicsMs / mujoco.physicsMs));
  const sum = engine => Object.values(engine).reduce((a, b) => a + b, 0);
  const total = pairedConfidence(samples.map(({rumoca, mujoco}) => sum(rumoca) / sum(mujoco)));
  return {status: physics.pValue <= 0.05 && total.pValue <= 0.05 ? 'passed' : 'failed', physics, total};
}
