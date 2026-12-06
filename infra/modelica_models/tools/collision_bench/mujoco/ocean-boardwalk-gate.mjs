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
  for (const {tick, delta, rumoca, subsequentSteps = []} of probes) {
    const steps = [{delta, converged: rumoca.solverConverged}, ...subsequentSteps];
    for (const [index, {delta, converged}] of steps.entries()) {
      const label = `probe tick ${tick} substep ${index + 1}`;
      for (const [name, limit] of Object.entries(oneStep)) atMost(`${label} ${name}`, delta[name], limit);
      same(`${label} active contact count`, ...delta.contacts);
      same(`${label} converged`, converged, true);
    }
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
  let logProbability = -comparable;
  let p = 2 ** logProbability;
  for (let i = 1; i <= comparable - faster; i++) {
    logProbability += Math.log2((comparable - i + 1) / i);
    p += 2 ** logProbability;
  }
  return {faster, comparable, pValue: Math.min(1, p)};
}

function comparePairs(samples, trialName, referenceName) {
  const physics = [];
  const total = [];
  for (const pair of samples) {
    const trial = pair[trialName], reference = pair[referenceName];
    const phases = Object.keys(reference);
    if (!phases.includes('physicsMs') || phases.length !== Object.keys(trial).length) return null;
    let trialTotal = 0, referenceTotal = 0;
    for (const phase of phases) {
      if (![trial[phase], reference[phase]].every(value => Number.isFinite(value) && value >= 0)) return null;
      trialTotal += trial[phase];
      referenceTotal += reference[phase];
    }
    if (trial.physicsMs <= 0 || reference.physicsMs <= 0) return null;
    physics.push(trial.physicsMs / reference.physicsMs);
    total.push(trialTotal / referenceTotal);
  }
  return {physics: pairedConfidence(physics), total: pairedConfidence(total)};
}

export function verifySpeed(parity, samples) {
  if (parity.status !== 'passed') return {status: 'blocked-by-parity'};
  if (samples.length < 8) return {status: 'insufficient-pairs'};
  const evidence = comparePairs(samples, 'rumoca', 'mujoco');
  if (!evidence) return {status: 'invalid-timing'};
  return {status: evidence.physics.pValue <= 0.05 && evidence.total.pValue <= 0.05 ? 'passed' : 'failed', ...evidence};
}

// Rerun the known-good compiler on the same runner. Here the null is no
// slowdown. Count historical wins and reject a reproducible regression in
// either duration, even if the candidate still beats MuJoCo.
export function verifyRetainedSpeed(samples) {
  if (samples.length < 8) return {status: 'insufficient-pairs'};
  const evidence = comparePairs(samples, 'baseline', 'candidate');
  if (!evidence) return {status: 'invalid-timing'};
  return {status: evidence.physics.pValue <= 0.05 || evidence.total.pValue <= 0.05 ? 'regressed' : 'passed', ...evidence};
}
