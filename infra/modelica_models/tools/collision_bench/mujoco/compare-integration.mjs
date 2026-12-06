// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import { mkdtemp, readFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';
import { groundGeometryBindings, wallTopologyBindings } from './pack-ground-geometry.mjs';

const args = process.argv.slice(2);
function valueFlag(name) {
  const flag = `--${name}=`;
  const index = args.findIndex(argument => argument.startsWith(flag));
  if (index < 0) return null;
  const value = args.splice(index, 1)[0].slice(flag.length);
  assert(value, `Provide a value for ${flag}`);
  return value;
}
const fusedArchive = valueFlag('fused-motion');
const fusedRowsArchive = valueFlag('fused-rows');
const floorArchive = valueFlag('floor-manifolds');
const groundRowsArchive = valueFlag('ground-rows');
const groundStepArchive = valueFlag('ground-and-step');
const stateIntervalArchive = valueFlag('control-interval');
const clockedArchive = valueFlag('clocked-plant');
const rigIntervalArchive = valueFlag('rig-control-interval');
const sampledRigArchive = valueFlag('sampled-rig');
const rigRateFlag = valueFlag('rig-sim-hz');
const rigHz = Number(rigRateFlag);
assert(!sampledRigArchive || stateIntervalArchive, 'Use --sampled-rig with --control-interval');
assert(Boolean(sampledRigArchive) === (rigRateFlag !== null) &&
  (!sampledRigArchive || (Number.isFinite(rigHz) && rigHz > 0)),
  'Specify --sampled-rig and a positive --rig-sim-hz together');
assert(!(stateIntervalArchive && rigIntervalArchive), 'Choose one control interval FMU');
const intervalArchive = stateIntervalArchive ?? rigIntervalArchive;
const policyArchive = valueFlag('arena-policy');
const walkingOnnx = valueFlag('walking-onnx');
const sittingOnnx = valueFlag('sitstand-onnx');
const pairedMujoco = valueFlag('paired-mujoco');
assert(!clockedArchive || (pairedMujoco && stateIntervalArchive),
  'Use --clocked-plant with --paired-mujoco and the algebraic --control-interval reference');
const publishRig = Boolean(rigIntervalArchive || sampledRigArchive);
assert(!publishRig || pairedMujoco, 'Rig publication requires --paired-mujoco to validate the body transforms');
const durationFlag = valueFlag('feedback-seconds');
const feedbackSeconds = Number(durationFlag);
assert(!args.some(argument => argument === '--feedback-seconds' || argument.startsWith('--feedback-seconds=')),
  'Specify the duration once as --feedback-seconds=SECONDS');
assert(durationFlag === null || (Number.isFinite(feedbackSeconds) && feedbackSeconds > 0 && pairedMujoco),
  'Use --feedback-seconds with a positive duration and --paired-mujoco');
const realtimeFlag = valueFlag('min-feedback-realtime');
const minimumRealtime = Number(realtimeFlag);
assert(realtimeFlag === null || (Number.isFinite(minimumRealtime) && minimumRealtime > 0 && pairedMujoco),
  'Use --min-feedback-realtime with a positive factor and --paired-mujoco');
const speedGateIndex = args.indexOf('--require-faster');
const requireFaster = speedGateIndex >= 0;
if (requireFaster) args.splice(speedGateIndex, 1);
const warmStartIndex = args.indexOf('--paired-warm-start');
const pairedWarmStart = warmStartIndex >= 0;
if (pairedWarmStart) args.splice(warmStartIndex, 1);
const finiteArenaIndex = args.indexOf('--finite-arena');
const finiteArena = finiteArenaIndex >= 0;
if (finiteArena) args.splice(finiteArenaIndex, 1);
const wallManifoldIndex = args.indexOf('--wall-manifolds');
const wallManifolds = wallManifoldIndex >= 0;
if (wallManifolds) args.splice(wallManifoldIndex, 1);
const reseededWalkIndex = args.indexOf('--reseeded-walk');
const reseededWalk = reseededWalkIndex >= 0;
if (reseededWalk) args.splice(reseededWalkIndex, 1);
const benchmark = args.at(-1) === '--time';
if (benchmark) args.pop();
const [archive, mujocoDirectory, microduckWeb, jcoModule, coupledArchive, articulatedArchive,
  trace, stepArchive, treeArchive, contactSystemArchive, motionArchive, assemblyArchive, sparseStepArchive] = args;
assert(jcoModule && Boolean(articulatedArchive) === Boolean(trace),
  'Usage: node compare-integration.mjs PROBE.fmu MUJOCO_PACKAGE MICRODUCK_WEB JCO_MODULE [COUPLED.fmu [ARTICULATED.fmu TRACE.json [STEP.fmu [TREE.fmu [CONTACT-SYSTEM.fmu [FREE-MOTION.fmu ASSEMBLY.fmu SPARSE-STEP.fmu]]]]]] [--time]');
assert([motionArchive, assemblyArchive, sparseStepArchive].every(file => Boolean(file) === Boolean(motionArchive)),
  'Provide the free-motion, assembly and step FMUs together for a partitioned plant');
assert(!(fusedArchive || fusedRowsArchive || floorArchive) || motionArchive,
  'Use --fused-motion, --fused-rows and --floor-manifolds alongside the separate FMUs');
assert(!floorArchive || fusedArchive, 'Use --floor-manifolds alongside --fused-motion');
assert(!groundRowsArchive || fusedArchive, 'Use --ground-rows alongside --fused-motion');
assert(!groundStepArchive || fusedArchive, 'Use --ground-and-step alongside --fused-motion');
assert(!intervalArchive || motionArchive, 'Use --control-interval alongside the separate FMUs');
assert(!policyArchive || ((floorArchive || groundRowsArchive || groundStepArchive || intervalArchive) && walkingOnnx && sittingOnnx),
  'Use --arena-policy alongside a ground collision FMU, --walking-onnx and --sitstand-onnx');
assert(!pairedMujoco || policyArchive, 'Use --paired-mujoco alongside the arena policy benchmark');
assert(!requireFaster || pairedMujoco, 'Use --require-faster with the paired MuJoCo replay');
assert(!pairedWarmStart || pairedMujoco, 'Use --paired-warm-start with the paired MuJoCo replay');
assert(!finiteArena || (pairedMujoco && intervalArchive), 'Use --finite-arena with --paired-mujoco and --control-interval');
assert(!wallManifolds || finiteArena, 'Use --wall-manifolds with --finite-arena');
assert(!reseededWalk || (wallManifolds && pairedWarmStart && feedbackSeconds === 30 && stateIntervalArchive),
  'Use --reseeded-walk with --wall-manifolds --paired-warm-start --feedback-seconds=30 and --control-interval');

const feedbackPositionTolerance = 2e-3;
const feedbackVelocityTolerance = 2e-2;

function extendedFeedbackAccuracy(reference, candidate, nq) {
  const maximumError = { position: 0, velocity: 0 };
  let firstToleranceViolation = null;
  for (let tick = 0; tick < reference.states.length; tick++) {
    const referenceState = reference.states[tick];
    const candidateState = candidate.states[tick];
    const error = { position: 0, velocity: 0 };
    for (let i = 0; i < referenceState.length; i++) {
      const coordinate = i < nq ? 'position' : 'velocity';
      error[coordinate] = Math.max(error[coordinate], Math.abs(referenceState[i] - candidateState[i]));
    }
    if (!firstToleranceViolation && (error.position > feedbackPositionTolerance || error.velocity > feedbackVelocityTolerance)) {
      firstToleranceViolation = { step: tick + 1, ...error };
    }
    maximumError.position = Math.max(maximumError.position, error.position);
    maximumError.velocity = Math.max(maximumError.velocity, error.velocity);
  }
  const referenceTrunk = reference.endpoint.slice(0, 3);
  const candidateTrunk = candidate.endpoint.slice(0, 3);
  return {
    maximumError,
    firstToleranceViolation,
    endpointTrunkTranslationErrorMeters: Math.hypot(...referenceTrunk.map((value, i) => value - candidateTrunk[i])),
    parityPassed: maximumError.position <= feedbackPositionTolerance && maximumError.velocity <= feedbackVelocityTolerance,
  };
}

const spec = JSON.parse(await readFile(join(mujocoDirectory, 'package.json'), 'utf8'));
assert.equal(spec.name, '@mujoco/mujoco');
assert.equal(spec.version, '3.11.0');

const { default: loadMujoco } = await import(pathToFileURL(resolve(mujocoDirectory, 'mujoco.js')));
const { buildFmu, writeBuildFiles } = await import(pathToFileURL(resolve(microduckWeb, 'scripts/build-fmu.mjs')));
const { loadFmuIndex, openFmuSession } = await import(pathToFileURL(resolve(microduckWeb, 'site/fmu-session.js')));

const source = `<mujoco>
  <option timestep="0.005" gravity="0 0 -9.81" integrator="Euler" solver="Newton">
    <flag warmstart="disable"/>
  </option>
  <default><geom condim="1" solref="0.02 1" solimp="0.95 0.95 0.001"/></default>
  <worldbody>
    <geom type="plane" size="0 0 0.1"/>
    <body pos="0 0 0.05">
      <joint type="slide" axis="0 0 1" armature="0.3" damping="8"/>
      <geom type="sphere" size="0.05" mass="1.7"/>
    </body>
  </worldbody>
</mujoco>`;
const scenarios = [
  { kind: 'free fall', q: 0.02, v: 0 },
  { kind: 'damped upward motion', q: 0.02, v: 0.3 },
  { kind: 'damped downward motion', q: 0.02, v: -1.8 },
  { kind: 'approaching in contact', q: -0.004, v: -0.2 },
  { kind: 'resting in contact', q: -0.002, v: 0 },
  { kind: 'separating in contact', q: -0.001, v: 0.2 },
  { kind: 'shallow contact', q: -0.0001, v: -0.005 },
];

const mu = await loadMujoco();
const model = mu.MjModel.from_xml_string(source);
const state = new mu.MjData(model);
const directory = await mkdtemp(join(tmpdir(), 'rumoca-mujoco-parity-'));

async function openProbe(file, destination, parameters = {}) {
  const { indexFile, indexSha256, files } = await buildFmu(await readFile(file), { jco: resolve(jcoModule) });
  await writeBuildFiles(destination, files);
  const base = pathToFileURL(join(destination, indexFile));
  const fetch = async url => new Response(await readFile(new URL(url)));
  const index = await loadFmuIndex(base, indexSha256, { fetch });
  return openFmuSession({ index, base, fetch, parameters });
}

async function openArenaPolicies(files) {
  const runtime = resolve(microduckWeb, 'site/vendor/onnxruntime-1.31.1');
  const ort = await import(pathToFileURL(join(runtime, 'ort.js')));
  ort.env.wasm.numThreads = 1;
  ort.env.wasm.wasmPaths = { mjs: pathToFileURL(join(runtime, 'ort-wasm-simd-threaded.js')).href };
  ort.env.wasm.wasmBinary = await readFile(join(runtime, 'ort-wasm-simd-threaded.wasm'));
  const sessions = [];
  try {
    for (const [name, path] of [['BEST_alpha_walking.onnx',walkingOnnx], ['BEST_alpha_sitstand.onnx',sittingOnnx]]) {
      const bytes = await readFile(path);
      const hash = createHash('sha256').update(bytes).digest('hex');
      assert.equal(hash, files[name], `ONNX bytes differ from the reference capture for ${name}`);
      sessions.push(await ort.InferenceSession.create(bytes, {executionProviders:['wasm']}));
    }
    const tensor = new ort.Tensor('float32', new Float32Array(61), [1,61]);
    return {
      async infer(values, sit) {
        tensor.data.set(values);
        const session = sessions[Number(sit)];
        const result = await session.run({[session.inputNames[0]]:tensor});
        const action = result[session.outputNames[0]].data;
        assert(action?.length === 14 && action.every(Number.isFinite), 'Invalid Pollen policy action');
        return action;
      },
      async close() {
        await Promise.all(sessions.map(session => session.release()));
      },
    };
  } catch (error) {
    await Promise.all(sessions.map(session => session.release()));
    throw error;
  }
}

let solver;
try {
  solver = await openProbe(archive, join(directory, 'integration'));
  const input = solver.bind_inputs(JSON.stringify(['position', 'velocity']));
  const output = solver.bind_outputs(JSON.stringify(['normalForce', 'positionNext', 'velocityNext']));
  const maximumError = [0, 0, 0];
  for (const { kind, q, v } of scenarios) {
    mu.mj_resetData(model, state);
    state.qpos[0] = q;
    state.qvel[0] = v;
    mu.mj_forward(model, state);
    const force = state.nefc ? state.efc_force[0] : 0;
    mu.mj_step(model, state);
    const expected = [force, state.qpos[0], state.qvel[0]];
    solver.write_bound(input, Float64Array.of(q, v));
    const actual = Array.from(solver.read_bound(output));
    for (const [i, tolerance] of [1e-9, 1e-12, 1e-12].entries()) {
      const error = Math.abs(actual[i] - expected[i]);
      maximumError[i] = Math.max(maximumError[i], error);
      assert(error <= tolerance, `${kind}, output ${i}: ${actual[i]} differs from ${expected[i]}`);
    }
  }
  const [forceN, positionM, velocityMPerS] = maximumError;
  console.log(JSON.stringify({ cases: scenarios.length, maximumError: { forceN, positionM, velocityMPerS } }));
  if (benchmark) {
    const packets = scenarios.map(({ q, v }) => Float64Array.of(q, v));
    const qpos = state.qpos, qvel = state.qvel;
    function rumoca(index) {
      solver.write_bound(input, packets[index]);
      const result = solver.read_bound(output);
      return result[0] + result[1] + result[2];
    }
    function mujoco(index) {
      const packet = packets[index];
      qpos[0] = packet[0];
      qvel[0] = packet[1];
      mu.mj_step(model, state);
      return (state.nefc ? state.efc_force[0] : 0) + qpos[0] + qvel[0];
    }
    console.log(JSON.stringify(benchmarkPair('one damped mechanical step with input/output', packets.length, rumoca, mujoco)));
  }
  if (coupledArchive) {
    await compareCoupledContacts(coupledArchive, join(directory, 'coupled'));
  }
  if (articulatedArchive) {
    await compareArticulatedContacts(articulatedArchive, join(directory, 'articulated'));
  }
  if (stepArchive) {
    await compareArticulatedContacts(stepArchive, join(directory, 'step'), true);
  }
  if (treeArchive) {
    await compareArticulatedTree(treeArchive, join(directory, 'tree'));
  }
  if (contactSystemArchive) {
    await compareContactSystem(contactSystemArchive, join(directory, 'contact-system'));
  }
  if (motionArchive) {
    await comparePartitionedPlant();
  }
} finally {
  solver?.free();
  state.delete();
  model.delete();
  await rm(directory, { recursive: true, force: true });
}

function benchmarkPair(workload, cases, rumoca, mujoco) {
  const rounds = 9, repetitions = 30_000, warmup = 5_000;
  const samples = { rumoca: [], mujoco: [] };
  function run(advance, count) {
    let digest = 0;
    const start = performance.now();
    for (let i = 0; i < count; i++) digest += advance(i % cases);
    return { digest, microseconds: 1000 * (performance.now() - start) / count };
  }
  run(rumoca, warmup);
  run(mujoco, warmup);
  for (let round = 0; round < rounds; round++) {
    const [left, right] = round % 2 ?
      [run(mujoco, repetitions), run(rumoca, repetitions)].reverse() :
      [run(rumoca, repetitions), run(mujoco, repetitions)];
    assert(Math.abs(left.digest - right.digest) <= 1e-7 * Math.max(1, Math.abs(right.digest)),
      'Timed implementations disagree on the output checksum');
    samples.rumoca.push(left.microseconds);
    samples.mujoco.push(right.microseconds);
  }
  const median = values => [...values].sort((a, b) => a - b)[(rounds - 1) / 2];
  const ratios = samples.rumoca.map((duration, round) => duration / samples.mujoco[round]);
  return { workload, rounds, repetitions, microsecondsPerStep: samples, medianRumocaToMujoco: median(ratios) };
}

function indexed(name, ...shape) {
  if (!shape.length) return [name];
  let indices = [[]];
  for (const length of shape) {
    indices = indices.flatMap(prefix => Array.from({ length }, (_, i) => [...prefix, i + 1]));
  }
  return indices.map(index => `${name}[${index.join(',')}]`);
}

function constraintProbe(component, dofs, rows, positions = 0) {
  const inputs = component.bind_inputs(JSON.stringify([
    ...indexed('mass', dofs, dofs), ...indexed('jacobian', rows, dofs),
    ...indexed('regularization', rows), ...indexed('reference', rows),
    ...indexed('free', dofs), ...indexed('frictionLimit', rows),
    ...(positions ? [...indexed('position', positions), ...indexed('velocity', dofs), ...indexed('damping', dofs)] : []),
  ]));
  const outputs = component.bind_outputs(JSON.stringify([
    ...indexed('acceleration', dofs), ...indexed('force', rows), 'converged',
    ...(positions ? [...indexed('positionNext', positions), ...indexed('velocityNext', dofs)] : []),
  ]));
  const jacobianOffset = dofs * dofs;
  const regularizationOffset = jacobianOffset + rows * dofs;
  const referenceOffset = regularizationOffset + rows;
  const freeOffset = referenceOffset + rows;
  const frictionOffset = freeOffset + dofs;
  return {
    packet(frame, damping) {
      const stepOffset = frictionOffset + rows;
      const packet = new Float64Array(stepOffset + (positions ? positions + 2 * dofs : 0));
      packet.fill(1, regularizationOffset, referenceOffset);
      packet.set(frame.mass);
      packet.set(frame.jacobian, jacobianOffset);
      packet.set(frame.regularization, regularizationOffset);
      packet.set(frame.reference, referenceOffset);
      packet.set(frame.free, freeOffset);
      packet.set(frame.frictionLimit, frictionOffset);
      if (positions) {
        packet.set(frame.position, stepOffset);
        packet.set(frame.velocity, stepOffset + positions);
        packet.set(damping, stepOffset + positions + dofs);
      }
      return packet;
    },
    solve(packet) {
      component.write_bound(inputs, packet);
      return component.read_bound(outputs);
    },
  };
}

function verifyCoupledWarmStart(component, probe, dofs, rows) {
  const mass = Array.from({ length: dofs * dofs }, (_, i) => Number(i % (dofs + 1) === 0));
  const jacobian = new Float64Array(rows * dofs);
  jacobian[0] = 1;
  jacobian[dofs + 20] = 1;
  const packet = probe.packet({
    mass, jacobian, regularization: new Float64Array(rows).fill(1),
    reference: [2, 2], free: new Float64Array(dofs), frictionLimit: [],
  });
  const warmEnabled = component.bind_inputs(JSON.stringify(['useWarmStart']));
  const warmInput = component.bind_inputs(JSON.stringify(indexed('warmAcceleration', dofs)));
  const steps = component.bind_outputs(JSON.stringify(indexed('solverSteps', 2)));
  const seed = new Float64Array(dofs);
  seed[0] = 1;
  component.write_bound(warmEnabled, Float64Array.of(1));
  // The first island is at its minimum. The second can make the whole
  // vector worse than free, even though the first would keep its seed.
  for (const [secondSeed, expectedSteps] of [[4, [1, 1]], [2.1, [0, 1]]]) {
    seed[20] = secondSeed;
    component.write_bound(warmInput, seed);
    const result = probe.solve(packet);
    assert.deepEqual(Array.from(component.read_bound(steps)), expectedSteps,
      `Full-system warm start with second-island seed ${secondSeed}`);
    assert(Math.abs(result[0] - 1) < 1e-12 && Math.abs(result[20] - 1) < 1e-12);
    assert.equal(result[dofs + rows], 1, 'The mixed warm-start solve did not converge');
  }
  component.write_bound(warmEnabled, Float64Array.of(0));
  console.log(JSON.stringify({ coupledWarmStartCases: 2 }));
}

async function compareCoupledContacts(file, destination) {
  const contactModel = mu.MjModel.from_xml_string(`<mujoco>
    <option timestep="0.005" integrator="Euler" solver="Newton" cone="pyramidal"
      jacobian="dense" tolerance="1e-13" gravity="0 0 -9.81"/>
    <default><geom condim="3" friction="0.7 0.005 0.0001" solref="0.02 1" solimp="0.95 0.95 0.001"/></default>
    <worldbody><geom type="plane" size="0 0 0.1"/>
      <body pos="0 0 0.05">
        <joint type="slide" axis="0 0 1" armature="0.3" frictionloss="0.06"/>
        <joint type="slide" axis="1 0 0" armature="0.1" frictionloss="0.03"/>
        <geom type="sphere" pos="-0.20 0 0" size="0.05" mass="0.85"/>
        <geom type="sphere" pos="0.20 0 0" size="0.05" mass="0.85"/>
      </body>
    </worldbody>
  </mujoco>`);
  const contactState = new mu.MjData(contactModel);
  const mass = new mu.DoubleBuffer(4);
  let component;
  try {
    component = await openProbe(file, destination);
    const rowCount = 10;
    const dofs = 2;
    const probe = constraintProbe(component, dofs, rowCount);
    const cases = [
      { height: 0.005, normal: 0.1, lateral: 0.2 },
      { height: 0.005, normal: -0.1, lateral: -0.2 },
      { height: 0.005, normal: 0, lateral: 0.00001 },
      { height: -0.003, normal: -0.15, lateral: 0 },
      { height: -0.001, normal: 0, lateral: 0.05 },
      { height: -0.002, normal: -0.1, lateral: 0.7 },
      { height: -0.002, normal: -0.1, lateral: -0.7 },
      { height: -0.001, normal: 0.7, lateral: 0 },
    ];
    const error = [0, 0];
    const frictionModes = new Set();
    for (const { height, normal, lateral } of cases) {
      mu.mj_resetData(contactModel, contactState);
      contactState.qpos[0] = height;
      contactState.qvel.set([normal, lateral]);
      mu.mj_forward(contactModel, contactState);
      const n = contactState.nefc;
      assert(n === dofs || n === rowCount, `Expected only dry friction and contact rows, found ${n}`);
      // The contact geometry and constraint coefficients come from the same
      // MuJoCo state. This comparison isolates the numerical contact solve.
      mu.mj_fullM(contactModel, contactState, mass);
      const result = probe.solve(probe.packet({
        mass: mass.GetView(),
        jacobian: contactState.efc_J.subarray(0, n * dofs),
        regularization: contactState.efc_R.subarray(0, n),
        reference: contactState.efc_aref.subarray(0, n),
        free: contactState.qacc_smooth,
        frictionLimit: contactState.efc_frictionloss.subarray(0, n),
      }));
      assert.equal(result[dofs + rowCount], 1, `Newton solver failed at ${height}, ${normal}, ${lateral}`);
      for (let row = 0; row < dofs; row++) {
        const limit = contactState.efc_frictionloss[row];
        const force = contactState.efc_force[row];
        assert(limit > 0, 'Expected dry friction rows before contact rows');
        if (Math.abs(force) < limit - 1e-10) frictionModes.add('interior');
        else frictionModes.add(force < 0 ? 'lower limit' : 'upper limit');
      }
      for (let i = 0; i < dofs + rowCount; i++) {
        const expected = i < dofs ? contactState.qacc[i] : (i - dofs < n ? contactState.efc_force[i - dofs] : 0);
        const delta = Math.abs(result[i] - expected);
        error[i < dofs ? 0 : 1] = Math.max(error[i < dofs ? 0 : 1], delta);
        assert(delta < 1e-7, `${height}, ${normal}, ${lateral}, output ${i}: ${result[i]} differs from ${expected}`);
      }
    }
    assert.deepEqual(frictionModes, new Set(['interior', 'lower limit', 'upper limit']));
    console.log(JSON.stringify({ coupledCases: cases.length, maximumError: { acceleration: error[0], forceN: error[1] } }));
  } finally {
    component?.free();
    mass.delete();
    contactState.delete();
    contactModel.delete();
  }
}

async function compareArticulatedContacts(file, destination, includeStep = false) {
  const { mujocoVersion, timestep, nv: dofs, nq, freeJoints, damping, frames } = JSON.parse(await readFile(trace, 'utf8'));
  assert.equal(mujocoVersion, spec.version, 'The trace was captured with a different MuJoCo runtime');
  assert.equal(timestep, 0.005, 'The trace does not use the 5 ms physics step');
  const rows = 48;
  assert.equal(dofs, 26, 'The articulated fixture expects 26 velocity coordinates');
  if (includeStep) {
    assert.equal(nq, 28, 'The articulated integrator expects 28 position coordinates');
    assert.deepEqual(freeJoints, [[0, 0], [21, 20]], 'Unexpected MuJoCo joint layout');
  }
  assert(frames.length > 0, 'The articulated trace is empty');
  const component = await openProbe(file, destination);
  try {
    const probe = constraintProbe(component, dofs, rows, includeStep ? nq : 0);
    if (!includeStep) verifyCoupledWarmStart(component, probe, dofs, rows);
    const maximumError = { acceleration: 0, constraintForce: 0 };
    if (includeStep) Object.assign(maximumError, { nextPosition: 0, nextVelocity: 0 });
    const packets = [];
    for (const frame of frames) {
      const active = frame.rowKind.length;
      assert(active <= rows, 'The trace exceeds the articulated fixture row capacity');
      assert(frame.rowKind.every(kind => kind >= 1 && kind <= 6), 'The trace contains an unsupported constraint kind');
      const packet = probe.packet(frame, damping);
      packets.push(packet);
      const result = probe.solve(packet);
      assert.equal(result[dofs + rows], 1, `Newton solver did not converge at ${frame.task} tick ${frame.tick}`);
      const acceleration = Math.max(...frame.acceleration.map((value, i) => Math.abs(value - result[i])));
      const constraintForce = Math.max(...Array.from({ length: rows },
        (_, i) => Math.abs((frame.force[i] ?? 0) - result[dofs + i])));
      assert(acceleration < 1e-7 && constraintForce < 1e-7,
        `Constraint solve differs at ${frame.task} tick ${frame.tick} by ${acceleration} and ${constraintForce}`);
      maximumError.acceleration = Math.max(maximumError.acceleration, acceleration);
      maximumError.constraintForce = Math.max(maximumError.constraintForce, constraintForce);
      if (includeStep) {
        const offset = dofs + rows + 1;
        const nextPosition = Math.max(...frame.positionNext.map((value, i) => Math.abs(value - result[offset + i])));
        const nextVelocity = Math.max(...frame.velocityNext.map((value, i) => Math.abs(value - result[offset + nq + i])));
        assert(nextPosition < 1e-10 && nextVelocity < 1e-9,
          `State update differs at ${frame.task} tick ${frame.tick} by ${nextPosition} and ${nextVelocity}`);
        maximumError.nextPosition = Math.max(maximumError.nextPosition, nextPosition);
        maximumError.nextVelocity = Math.max(maximumError.nextVelocity, nextVelocity);
      }
    }
    console.log(JSON.stringify({ articulatedCases: frames.length, dofs, maximumError }));
    if (benchmark) {
      const rounds = 20;
      const start = performance.now();
      for (let round = 0; round < rounds; round++) {
        for (const packet of packets) probe.solve(packet);
      }
      console.log(JSON.stringify({ workload: includeStep ? 'articulated constrained step with FMI input/output'
        : 'articulated constraint solve with FMI input/output',
        solves: rounds * frames.length, rumocaMicrosecondsPerSolve: 1000 * (performance.now() - start) / (rounds * frames.length) }));
    }
  } finally {
    component.free();
  }
}

function robotGeometry() {
  return [
    ['mountPosition', 14, 3], ['mountOrientation', 14, 4], ['axis', 14, 3],
    ['referencePosition', 14], ['armature', 14], ['mass', 15], ['centerOfMass', 15, 3],
    ['principalAxes', 15, 4], ['principalInertia', 15, 3], ['gravity', 3],
  ];
}

async function compareArticulatedTree(file, destination) {
  const { mujocoVersion, nv: referenceDofs, bodyParameters, frames } = JSON.parse(await readFile(trace, 'utf8'));
  const dofs = 20;
  assert.equal(mujocoVersion, spec.version, 'The trace was captured with a different MuJoCo runtime');
  assert.deepEqual(bodyParameters.parent, [0, 1, 2, 3, 4, 5, 1, 7, 8, 9, 1, 11, 12, 13, 14],
    'The recorded articulated tree has a different topology');
  assert(frames.length > 0, 'The articulated tree trace is empty');
  const geometryFields = robotGeometry();
  const component = await openProbe(file, destination);
  try {
    const geometry = component.bind_inputs(JSON.stringify(geometryFields.flatMap(field => indexed(...field))));
    component.write_bound(geometry, Float64Array.from(geometryFields.flatMap(([name]) => bodyParameters[name])));
    const checkKinematics = frames.every(frame => frame.bodyPosition && frame.bodyRotation && frame.jointAxis);
    const state = component.bind_inputs(JSON.stringify([
      ...indexed('trunkPosition', 3),
      ...indexed('trunkOrientation', 4), ...indexed('jointPosition', 14), ...indexed('velocity', dofs),
    ]));
    const outputs = component.bind_outputs(JSON.stringify([
      ...indexed('massMatrix', dofs, dofs), ...indexed('bias', dofs),
      ...indexed('bodyPosition', 15, 3), ...indexed('bodyRotation', 15, 3, 3), ...indexed('jointAxis', 14, 3),
    ]));
    const maximumError = { mass: 0, bias: 0, kinematics: 0 };
    for (const frame of frames) {
      component.write_bound(state, Float64Array.from([
        ...frame.position.slice(0, 21), ...frame.velocity.slice(0, dofs),
      ]));
      const actual = component.read_bound(outputs);
      for (let row = 0; row < dofs; row++) {
        const bias = Math.abs(actual[dofs * dofs + row] - frame.bias[row]);
        assert(bias < 1e-9, `Bias differs at ${frame.task} tick ${frame.tick}, row ${row}`);
        maximumError.bias = Math.max(maximumError.bias, bias);
        for (let column = 0; column < dofs; column++) {
          const mass = Math.abs(actual[row * dofs + column] - frame.mass[row * referenceDofs + column]);
          assert(mass < 1e-10, `Mass differs at ${frame.task} tick ${frame.tick}, row ${row}, column ${column}`);
          maximumError.mass = Math.max(maximumError.mass, mass);
        }
      }
      if (checkKinematics) {
        const expected = [
          ...frame.bodyPosition.slice(3, 48), ...frame.bodyRotation.slice(9, 144), ...frame.jointAxis.slice(3, 45),
        ];
        const offset = dofs * dofs + dofs;
        const error = Math.max(...expected.map((value, i) => Math.abs(actual[offset + i] - value)));
        assert(error < 1e-10, `Kinematics differ by ${error} at ${frame.task} tick ${frame.tick}`);
        maximumError.kinematics = Math.max(maximumError.kinematics, error);
      }
    }
    console.log(JSON.stringify({ massAndBiasCases: frames.length, dofs, maximumError }));
  } finally {
    component.free();
  }
}

function contactSettings(dofs, bodies, settings, damping) {
  return {
    fields: [
      ...indexed('damping', dofs), ...indexed('bodyInverseWeight', bodies), ...indexed('dryFriction', dofs),
      ...indexed('jointInverseWeight', dofs), ...indexed('jointReference', dofs, 2), ...indexed('jointImpedance', dofs, 5),
      'frictionImpedanceRatio',
    ],
    values: [
      ...damping, ...settings.inverseWeight.filter((_, i) => i % 2 === 0), ...settings.dryFriction,
      ...settings.jointWeight, ...settings.jointSolverReference, ...settings.jointSolverImpedance,
      settings.frictionImpedanceRatio,
    ],
  };
}

function contactInputNames(slots) {
  return [
    'contactCount', ...indexed('bodyPair', slots, 2), ...indexed('contactDimension', slots),
    ...indexed('point', slots, 3), ...indexed('basis', slots, 3, 3), ...indexed('friction', slots, 5),
    ...indexed('gap', slots), ...indexed('contactReference', slots, 2), ...indexed('contactImpedance', slots, 5),
  ];
}

function contactPacket(contacts, slots) {
  assert(contacts.length <= slots, 'Contact count exceeds the fixture capacity');
  const values = (width, select) => [
    ...contacts.flatMap(select),
    ...Array((slots - contacts.length) * width).fill(0),
  ];
  return [
    contacts.length, ...values(2, item => [item.bodyA, item.bodyB]), ...values(1, item => [item.dimension]),
    ...values(3, item => item.position), ...values(9, item => item.frame), ...values(5, item => item.friction),
    ...values(1, item => [item.distance - item.margin]), ...values(2, item => item.solref), ...values(5, item => item.solimp),
  ];
}

function recordedContactPacket(frame, slots) {
  assert(frame.rowKind.every(kind => kind === 1 || kind === 6), 'Trace contains unsupported row types');
  return contactPacket(frame.contacts, slots);
}

async function compareContactSystem(file, destination) {
  const { frames, contactTopology, nv, nq, damping, mujocoVersion, timestep } = JSON.parse(await readFile(trace, 'utf8'));
  const bodies = 17, joints = 16, capacity = 48, slots = 7;
  assert.equal(mujocoVersion, spec.version);
  assert.equal(timestep, 0.005);
  assert.equal(nv, 26);
  assert.equal(nq, 28);
  assert.deepEqual(contactTopology.parent, [0,1,2,3,4,5,6,2,8,9,10,2,12,13,14,15,1]);
  assert.deepEqual(contactTopology.firstDof, [0,1,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21]);
  assert.deepEqual(contactTopology.dofCount, [0,6,1,1,1,1,1,1,1,1,1,1,1,1,1,1,6]);
  assert.deepEqual(contactTopology.joint, Array.from({ length: bodies }, (_, i) => i));

  const component = await openProbe(file, destination);
  try {
    const settings = contactSettings(nv, bodies, contactTopology, damping);
    const fixed = component.bind_inputs(JSON.stringify(settings.fields));
    const state = component.bind_inputs(JSON.stringify([
      ...indexed('mass', nv, nv), ...indexed('free', nv), ...indexed('position', nq), ...indexed('velocity', nv),
      ...indexed('bodyPosition', bodies, 3), ...indexed('bodyRotation', bodies, 3, 3),
      ...indexed('jointAnchor', joints, 3), ...indexed('jointAxis', joints, 3),
      ...contactInputNames(slots),
    ]));
    const outputs = component.bind_outputs(JSON.stringify([
      'rowCount', 'converged', ...indexed('jacobian', capacity, nv), ...indexed('reference', capacity),
      ...indexed('regularization', capacity), ...indexed('frictionLimit', capacity), ...indexed('acceleration', nv),
      ...indexed('force', capacity), ...indexed('positionNext', nq), ...indexed('velocityNext', nv),
    ]));
    component.write_bound(fixed, Float64Array.from(settings.values));
    const error = { jacobian: 0, reference: 0, regularization: 0, frictionLimit: 0,
      acceleration: 0, force: 0, positionNext: 0, velocityNext: 0 };
    let totalRows = 0;
    const packets = [];
    for (const frame of frames) {
      const packet = Float64Array.from([
        ...frame.mass, ...frame.free, ...frame.position, ...frame.velocity, ...frame.bodyPosition,
        ...frame.bodyRotation, ...frame.jointAnchor, ...frame.jointAxis, ...recordedContactPacket(frame, slots),
      ]);
      packets.push(packet);
      component.write_bound(state, packet);
      const actual = component.read_bound(outputs);
      const rowCount = frame.rowKind.length;
      assert.equal(actual[0], rowCount, `Row count differs at tick ${frame.tick}`);
      assert.equal(actual[1], 1, `Constraint solve did not converge at tick ${frame.tick}`);
      totalRows += rowCount;
      let offset = 2;
      for (const [name, paddedSize, tolerance] of [
        ['jacobian', capacity * nv, 1e-12], ['reference', capacity, 1e-10],
        ['regularization', capacity, 1e-10], ['frictionLimit', capacity, 1e-12],
        ['acceleration', nv, 1e-7], ['force', capacity, 1e-7],
        ['positionNext', nq, 1e-10], ['velocityNext', nv, 1e-9],
      ]) {
        let difference = 0;
        for (const [i, expected] of frame[name].entries()) {
          difference = Math.max(difference, Math.abs(actual[offset + i] - expected));
        }
        assert(difference <= tolerance, `${name} differs by ${difference} at ${frame.task} tick ${frame.tick}`);
        error[name] = Math.max(error[name], difference);
        offset += paddedSize;
      }
    }
    console.log(JSON.stringify({ contactSystemCases: frames.length, assembledRows: totalRows, maximumError: error }));
    if (benchmark) {
      const start = performance.now(), rounds = 20;
      for (let round = 0; round < rounds; round++) {
        for (const packet of packets) {
          component.write_bound(state, packet);
          component.read_bound(outputs);
        }
      }
      console.log(JSON.stringify({ workload: 'assemble constraints and advance the articulated state with FMI input/output',
        solves: rounds * frames.length, microsecondsPerSolve: 1000 * (performance.now() - start) / (rounds * frames.length) }));
    }
  } finally {
    component.free();
  }
}

function verifyNewtonIterations(model, data, frames, solveFrame, warmStart) {
  let acceptedSteps = 0;
  for (const [index, frame] of frames.entries()) {
    mu.mj_resetData(model, data);
    data.qpos.set(frame.position);
    data.qvel.set(frame.velocity);
    data.ctrl.set(frame.control);
    data.qfrc_applied.set(frame.nonServoEffort);
    if (warmStart) data.qacc_warmstart.set(frame.warmAcceleration);
    mu.mj_forward(model, data);
    const duckIsland = data.dof_island[0];
    const ballIsland = data.dof_island[20];
    const expected = [
      duckIsland < 0 ? 0 : data.solver_niter[duckIsland],
      ballIsland < 0 || ballIsland === duckIsland ? 0 : data.solver_niter[ballIsland],
    ];
    const steps = solveFrame(index);
    assert.deepEqual(Array.from(steps), expected,
      `Newton iterations at ${frame.task} tick ${frame.tick} with warmStart=${warmStart}`);
    acceptedSteps += expected[0] + expected[1];
  }
  console.log(JSON.stringify({ newtonIterationCases: frames.length, acceptedSteps, warmStart }));
}

async function comparePartitionedPlant() {
  const { frames, contactTopology, nv: dofs, nq, damping, bodyParameters, servo, arenaBall, groundGeometry,
    trajectories, timestep, policy, modelSha256 } =
    JSON.parse(await readFile(trace, 'utf8'));
  const robotDofs = 20, hinges = 14, robotBodies = 15, bodies = 17, slots = 7, rows = 48;
  assert.equal(dofs, 26);
  assert.equal(nq, 28);
  assert.equal(servo.length, hinges);
  const sessions = [];
  let policies;
  async function openStage(file, label, parameters) {
    const component = await openProbe(file, join(directory, label), parameters);
    sessions.push(component);
    return component;
  }
  function fixed(component, names, values) {
    component.write_bound(component.bind_inputs(JSON.stringify(names)), Float64Array.from(values));
  }
  function stage(component, inputs, outputs, extraNames = []) {
    const input = component.bind_inputs(JSON.stringify(inputs.flatMap(field => indexed(...field))));
    const output = component.bind_outputs(JSON.stringify(outputs.flatMap(field => indexed(...field)).concat(extraNames)));
    const buffer = new Float64Array(inputs.reduce((size, [, ...shape]) =>
      size + shape.reduce((product, count) => product * count, 1), 0));
    return (...blocks) => {
      let offset = 0;
      for (const block of blocks) {
        buffer.set(block, offset);
        offset += block.length;
      }
      component.write_bound(input, buffer);
      return component.read_bound(output);
    };
  }

  try {
    const tree = await openStage(treeArchive, 'partitioned-tree');
    const motion = await openStage(motionArchive, 'partitioned-motion');
    const fused = fusedArchive ? await openStage(fusedArchive, 'fused-motion') : null;
    const fusedRows = fusedRowsArchive ? await openStage(fusedRowsArchive, 'fused-rows') : null;
    const floorStage = floorArchive ? await openStage(floorArchive, 'floor-manifolds') : null;
    const groundRows = groundRowsArchive ? await openStage(groundRowsArchive, 'ground-rows') : null;
    const assembly = await openStage(assemblyArchive, 'partitioned-assembly');
    const step = await openStage(sparseStepArchive, 'partitioned-step');
    const groundStep = groundStepArchive ? await openStage(groundStepArchive, 'ground-and-step') : null;
    const intervalPlant = intervalArchive ? await openStage(intervalArchive, 'control-interval') : null;
    const posePlant = sampledRigArchive ? await openStage(sampledRigArchive, 'sampled-rig') : null;
    const clockedSettings = [];
    function configure(components, names, values) {
      for (const component of components.filter(Boolean)) fixed(component, names, values);
      if (clockedArchive && components.includes(intervalPlant)) clockedSettings.push([names, values]);
    }
    const geometry = robotGeometry();
    if (posePlant) {
      const poseFields = geometry.filter(([name]) => ['mountPosition','mountOrientation','axis','referencePosition'].includes(name));
      fixed(posePlant, poseFields.flatMap(field => indexed(...field)), poseFields.flatMap(([name]) => bodyParameters[name]));
    }
    configure([tree, fused, fusedRows, intervalPlant], geometry.flatMap(field => indexed(...field)),
      geometry.flatMap(([name]) => bodyParameters[name]));
    const servoFields = [
      ['dof'], ['gear'], ['gain'], ['bias', 3], ['controlRange', 2], ['forceRange', 2],
    ];
    const motionParameters = [
      'ballMass', ...indexed('ballInertia', 3), ...indexed('ballPrincipalAxes', 4),
      ...indexed('damping', dofs),
      ...servoFields.flatMap(([name, ...shape]) => indexed(
        'servo' + name[0].toUpperCase() + name.slice(1), hinges, ...shape)),
    ];
    const motionValues = [
      arenaBall.mass, ...arenaBall.inertia, ...arenaBall.principalAxes, ...damping,
      ...servoFields.flatMap(([name]) => servo.flatMap(servo => servo[name])),
    ];
    configure([motion, fused, fusedRows, intervalPlant], motionParameters, motionValues);
    fixed(motion, indexed('gravity', 3), bodyParameters.gravity);
    const settings = contactSettings(dofs, bodies, contactTopology, damping);
    configure([assembly, fusedRows, groundRows, groundStep, intervalPlant],
      settings.fields.slice(dofs), settings.values.slice(dofs));
    let plane;
    if (floorStage || groundRows || groundStep || intervalPlant) {
      assert(groundGeometry?.meshes.length, 'The ground replay needs a capture with Pollen collision geometry');
      assert(frames.every(frame => frame.contacts.every(contact => contact.geomA === groundGeometry.floor)),
        'The ground fixture supports contacts with the arena plane');
      plane = frames[0].groundGeometries[0];
      assert(frames.every(frame => frame.groundGeometries[0].every((value, i) => value === plane[i])),
        'The ground fixture expects the same arena plane in every frame');
      const bindings = groundGeometryBindings(groundGeometry.meshes);
      for (const [name, shape, values] of bindings) {
        configure([floorStage, groundRows, groundStep, intervalPlant], indexed(name, ...shape), values);
      }
    }
    for (const component of [step, groundStep].filter(Boolean)) {
      fixed(component, indexed('damping', dofs), damping);
    }

    const robotPose = [
      ['bodyPosition', robotBodies, 3], ['bodyRotation', robotBodies, 3, 3], ['jointAxis', hinges, 3],
    ];
    const worldPose = [
      ['bodyPosition', bodies, 3], ['bodyRotation', bodies, 3, 3],
      ['jointAnchor', bodies - 1, 3], ['jointAxis', bodies - 1, 3],
    ];
    const advanceTree = stage(tree, [
      ['trunkPosition', 3], ['trunkOrientation', 4], ['jointPosition', hinges], ['velocity', robotDofs],
    ], [['massMatrix', robotDofs, robotDofs], ['bias', robotDofs], ...robotPose]);
    const motionState = [['position', nq], ['velocity', dofs], ['control', hinges], ['nonServoEffort', dofs]];
    const motionOutputs = [
      ['massMatrix', dofs, dofs], ['freeAcceleration', dofs], ...worldPose, ['bias', dofs], ['actuatorEffort', dofs],
    ];
    const advanceMotion = stage(motion, [
      ['robotMassMatrix', robotDofs, robotDofs], ['robotBias', robotDofs],
      ['robotPosition', robotBodies, 3], ['robotRotation', robotBodies, 3, 3], ['robotJointAxis', hinges, 3],
      ...motionState,
    ], motionOutputs);
    const advanceFused = fused ? stage(fused, motionState, motionOutputs) : null;
    const constraintFields = [
      ['jacobian', rows, dofs], ['reference', rows], ['regularization', rows], ['frictionLimit', rows],
    ];
    const contactFields = contactInputNames(slots).map(name => [name]);
    const advanceAssembly = stage(assembly, [
      ...worldPose, ['velocity', dofs], ...contactFields,
    ], constraintFields);
    const advanceFusedRows = fusedRows ? stage(fusedRows, [...motionState, ...contactFields],
      [...motionOutputs, ...constraintFields]) : null;
    const meshCount = groundGeometry?.meshes.length;
    const advanceFloor = floorStage ? stage(floorStage,
      [['bodyOrigin', bodies, 3], ['bodyRotation', bodies, 3, 3], ['planeOrigin', 3], ['planeNormal', 3], ['margin']],
      [['count', meshCount], ['gap', meshCount, 3], ['point', meshCount, 3, 3], ['sphereGap'], ['spherePoint', 3],
        ['contactFrame', 3, 3]]) : null;
    const arrayLength = (component, name) =>
      JSON.parse(component.variable_names()).filter(variable => variable.startsWith(`${name}[`)).length;
    const groundRowCapacity = groundRows ? arrayLength(groundRows, 'packedRows') / (dofs + 3) : 0;
    if (groundRows) assert(Number.isInteger(groundRowCapacity) && groundRowCapacity >= rows);
    const packedGroundRowNames = groundRows ? [dofs, 1, 1, 1].flatMap((width, block) => {
      const offset = block === 0 ? 0 : groundRowCapacity * (dofs + block - 1);
      return Array.from({ length: rows * width }, (_, i) => `packedRows[${offset + i + 1}]`);
    }) : [];
    const advanceGroundRows = groundRows ? stage(groundRows, [
      ['bodyOrigin', bodies, 3], ...worldPose.slice(1), ['velocity', dofs],
      ['planeOrigin', 3], ['planeNormal', 3], ['margin'],
    ], [], packedGroundRowNames) : null;
    const replaySource = intervalPlant ? 'control-interval' : groundStep ? 'ground-and-step' : groundRows ? 'ground-rows' : 'floor-manifolds';
    const replaySolver = intervalPlant ?? groundStep ?? step;
    const floorPose = plane && Float64Array.from([...plane.slice(0,3), plane[5],plane[8],plane[11],0]);
    function generatedGroundPacket(positions, rotations) {
      const manifolds = advanceFloor(positions, rotations, floorPose);
      const contacts = [];
      const sphereOffset = 13*meshCount;
      const frame = [...manifolds.subarray(sphereOffset+4)];
      const solimp = [.9,.95,.001,.5,2];
      for (const [slot, {body}] of groundGeometry.meshes.entries()) {
        for (let witness = 0; witness < manifolds[slot]; witness++) {
          const positionOffset = 4*meshCount + 9*slot + 3*witness;
          contacts.push({
            bodyA: 1, bodyB: body, dimension: 3, frame, solimp, solref:[.02,1], margin:0,
            friction:[1,1,.005,.0001,.0001], distance:manifolds[meshCount + 3*slot + witness],
            position:[...manifolds.subarray(positionOffset, positionOffset+3)],
          });
        }
      }
      const sphereGap = manifolds[sphereOffset];
      if (sphereGap < 0) contacts.push({
        bodyA:1, bodyB:bodies, dimension:6, frame, solimp, solref:[.025,.7], margin:0,
        friction:[1,1,.01,.003,.003], distance:sphereGap, position:[...manifolds.subarray(sphereOffset+1,sphereOffset+4)],
      });
      return Float64Array.from(contactPacket(contacts, slots));
    }
    const exerciseWarmStart = frames.every(frame => frame.warmAcceleration?.length === dofs);
    const hasNumericStatus = JSON.parse(step.variable_names()).includes('convergence');
    const booleanStatus = hasNumericStatus ? step.bind_outputs(JSON.stringify(['converged'])) : null;
    const advanceStep = stage(step, [
      ['mass', dofs, dofs], ['free', dofs], ['position', nq], ['velocity', dofs], ...constraintFields,
      ...(exerciseWarmStart ? [['warmAcceleration', dofs]] : []),
    ], [['acceleration', dofs], ['positionNext', nq], ['velocityNext', dofs], ['force', rows],
        [hasNumericStatus ? 'convergence' : 'converged']]);

    const stateFields = [['acceleration', dofs], ['positionNext', nq], ['velocityNext', dofs]];
    const stepOutputs = component => [...stateFields, ['force', arrayLength(component, 'force')], ['convergence']];
    const intervalOutputs = intervalPlant ? stepOutputs(intervalPlant) : [];
    const rigNames = [];
    if (publishRig) {
      const origins = indexed('rigPosition', robotBodies, 3);
      const rotations = indexed('rigRotation', robotBodies, 3, 3);
      for (let body = 0; body < robotBodies; body++) {
        rigNames.push(...origins.slice(3*body,3*body+3), ...rotations.slice(9*body,9*body+9));
      }
    }
    const samplePose = posePlant ? stage(posePlant, [['position', 7 + hinges]], [], rigNames) : null;
    const stateOutputCount = intervalOutputs.reduce((count, [, width = 1]) => count + width, 0);
    const intervalInputs = [
      ...motionState, ['planeOrigin', 3], ['planeNormal', 3], ['margin'],
      ...(exerciseWarmStart ? [['warmAcceleration', dofs]] : []),
    ];
    const advancePlant = intervalPlant ? stage(intervalPlant, intervalInputs, intervalOutputs,
      rigIntervalArchive ? rigNames : []) : null;
    const advanceGroundStep = groundStep ? stage(groundStep, [
      ['massMatrix', dofs, dofs], ['freeAcceleration', dofs], ['bodyOrigin', bodies, 3], ...worldPose.slice(1),
      ['position', nq], ['velocity', dofs], ['planeOrigin', 3], ['planeNormal', 3], ['margin'],
      ...(exerciseWarmStart ? [['warmAcceleration', dofs]] : []),
    ], stepOutputs(groundStep)) : null;

    const inertiaEnd = dofs * dofs + dofs;
    const geometryEnd = inertiaEnd + bodies * 12 + (bodies - 1) * 6;
    const packets = frames.map(frame => ({
      tree: Float64Array.from([...frame.position.slice(0, 21), ...frame.velocity.slice(0, robotDofs)]),
      state: Float64Array.from([...frame.position, ...frame.velocity]),
      velocity: Float64Array.from(frame.velocity),
      effort: Float64Array.from([...frame.control, ...frame.nonServoEffort]),
      contacts: Float64Array.from(recordedContactPacket(frame, slots)),
      warm: Float64Array.from(exerciseWarmStart ? frame.warmAcceleration : []),
    }));
    let maximumError;
    function verify(frame, values, offset, reference, tolerance) {
      const error = Math.max(...frame[reference].map((value, i) => Math.abs(values[offset + i] - value)));
      assert(error <= tolerance, `${reference} differs by ${error} at ${frame.task} tick ${frame.tick}`);
      maximumError[reference] = Math.max(maximumError[reference] ?? 0, error);
    }
    const labels = ['inertial tree', 'free motion', 'row assembly', 'constraint solve and integration'];
    const times = new Float64Array(labels.length);
    function verifyStep(reference, actual) {
      verify(reference, actual, 0, 'acceleration', 1e-7);
      verify(reference, actual, dofs, 'positionNext', 1e-10);
      verify(reference, actual, dofs + nq, 'velocityNext', 1e-9);
      verify(reference, actual, 2 * dofs + nq, 'force', 1e-7);
      assert.equal(actual.at(-1), 1, `Constraint solve did not converge at tick ${reference.tick}`);
    }
    function advance(packet, source, reference) {
      const start = performance.now();
      if (source === 'control-interval') {
        const result = advancePlant(packet.state, packet.effort, floorPose, packet.warm);
        const actual = rigIntervalArchive ? result.subarray(0,stateOutputCount) : result;
        if (rigIntervalArchive) packet.rig = result.subarray(stateOutputCount);
        times[3] += performance.now() - start;
        if (reference) verifyStep(reference, actual);
        return actual;
      }
      const robot = source === 'split' ? advanceTree(packet.tree) : null;
      const treeTime = robot ? performance.now() : start;
      const fusedOutput = source === 'fused-rows'
        ? advanceFusedRows(packet.state, packet.effort, packet.contacts) : null;
      const free = fusedOutput ?? (robot ? advanceMotion(robot, packet.state, packet.effort)
        : advanceFused(packet.state, packet.effort));
      const motionTime = performance.now();
      const pose = free.subarray(inertiaEnd, geometryEnd);
      let constraints;
      let actual;
      let assemblyTime = motionTime;
      if (source === 'ground-and-step') {
        actual = advanceGroundStep(free.subarray(0, geometryEnd), packet.state, floorPose, packet.warm);
      } else {
        if (fusedOutput) {
          constraints = fusedOutput.subarray(geometryEnd + 2 * dofs);
        } else if (source === 'ground-rows') {
          constraints = advanceGroundRows(pose, packet.velocity, floorPose);
        } else {
          const contacts = source === 'floor-manifolds'
            ? generatedGroundPacket(pose.subarray(0, 3 * bodies), pose.subarray(3 * bodies, 12 * bodies))
            : packet.contacts;
          constraints = advanceAssembly(pose, packet.velocity, contacts);
        }
        assemblyTime = performance.now();
        actual = advanceStep(free.subarray(0, inertiaEnd), packet.state, constraints, packet.warm);
      }
      times[0] += treeTime - start;
      times[1] += motionTime - treeTime;
      times[2] += assemblyTime - motionTime;
      times[3] += performance.now() - assemblyTime;
      if (reference) {
        verify(reference, free, 0, 'mass', 1e-10);
        verify(reference, free, dofs * dofs, 'free', 1e-9);
        verify(reference, free, geometryEnd, 'bias', 1e-9);
        verify(reference, free, geometryEnd + dofs, 'actuatorEffort', 1e-11);
        if (constraints) verify(reference, constraints, 0, 'jacobian', 1e-12);
        if (source !== 'ground-and-step' && hasNumericStatus) {
          assert.equal(actual.at(-1), step.read_bound(booleanStatus)[0]);
        }
        verifyStep(reference, actual);
      }
      return actual;
    }
    const modes = [{source: 'split', warmStart: false}];
    if (exerciseWarmStart) modes.push({source: 'split', warmStart: true});
    if (fused) modes.push({source: 'fused', warmStart: exerciseWarmStart});
    if (fusedRows) modes.push({source: 'fused-rows', warmStart: exerciseWarmStart});
    if (floorStage) modes.push({source: 'floor-manifolds', warmStart: exerciseWarmStart});
    if (groundRows) modes.push({source: 'ground-rows', warmStart: exerciseWarmStart});
    if (groundStep) modes.push({source: 'ground-and-step', warmStart: exerciseWarmStart});
    if (intervalPlant) modes.push({source: 'control-interval', warmStart: exerciseWarmStart});
    function solverFor(source) {
      if (source === 'control-interval') return intervalPlant;
      return source === 'ground-and-step' ? groundStep : step;
    }
    function setWarmStart(component, enabled) {
      if (exerciseWarmStart) fixed(component, ['useWarmStart'], [Number(enabled)]);
    }
    for (const { source, warmStart } of modes) {
      setWarmStart(solverFor(source), warmStart);
      maximumError = {};
      frames.forEach((frame, i) => advance(packets[i], source, frame));
      console.log(JSON.stringify({ partitionedPlantCases: frames.length, source, warmStart, maximumError }));
    }
    // The integrated plant advances all four substeps on a single read.
    const callsPerInterval = intervalPlant ? 1 : 4;
    if (intervalPlant) fixed(intervalPlant, ['substeps'], [4]);
    function advanceInterval(interval, task, tick) {
      let actual;
      for (let substep = 0; substep < callsPerInterval; substep++) {
        actual = advance(interval, replaySource);
        assert.equal(actual.at(-1), 1, `Constraint solve did not converge at ${task} tick ${tick} substep ${substep}`);
        interval.state = actual.subarray(dofs, 2*dofs + nq);
        interval.velocity = actual.subarray(dofs + nq, 2*dofs + nq);
        if (exerciseWarmStart) interval.warm = actual.subarray(0, dofs);
      }
      return actual;
    }
    if (policyArchive) {
      assert(policy?.files && trajectories?.every(trajectory => trajectory.policyInputs && trajectory.policyActions),
        'Capture the reference with --feedback for a policy evaluation');
      const policyStage = await openStage(policyArchive, 'arena-policy');
      fixed(policyStage, indexed('home', hinges), policy.home);
      fixed(policyStage, indexed('gyroMount', 4), policy.gyroMount);
      const observe = stage(policyStage, [
        ['position', nq], ['velocity', dofs], ['previousAction', hinges], ['command', 13],
      ], [['observation', 61]]);
      const servoCommand = stage(policyStage, [['action', hinges]], [['servoCommand', hinges]]);
      policies = await openArenaPolicies(policy.files);
      const records = Object.fromEntries(trajectories.map(trajectory => [trajectory.task, trajectory]));
      const zeroAction = new Float64Array(hinges);
      const sitPolicy = (task, tick) => task === 'sit' && tick >= 30;
      maximumError = {};
      for (const frame of frames) {
        const trajectory = records[frame.task], tick = frame.tick;
        const reference = { ...frame, observation: trajectory.policyInputs[tick], action: trajectory.policyActions[tick] };
        const previous = tick ? trajectory.policyActions[tick-1] : zeroAction;
        const features = Float32Array.from(observe(frame.position, frame.velocity, previous, reference.observation.slice(48)));
        verify(reference, features, 0, 'observation', 2e-6);
        const action = await policies.infer(features, sitPolicy(frame.task, tick));
        verify(reference, action, 0, 'action', 3e-6);
        verify(reference, servoCommand(action), 0, 'control', 4e-6);
      }
      console.log(JSON.stringify({ policyCases: frames.length, maximumError }));
      for (const trajectory of trajectories) {
        const i = frames.findIndex(frame => frame.task === trajectory.task && frame.tick === 0);
        assert(i >= 0, `Missing initial state for ${trajectory.task}`);
        const interval = { ...packets[i], effort: new Float64Array(hinges + dofs) };
        let actual, previous = zeroAction;
        let policyMilliseconds = 0;
        const start = performance.now();
        for (const [tick, target] of trajectory.policyInputs.entries()) {
          const policyStart = performance.now();
          const observation = observe(interval.state.subarray(0,nq), interval.velocity, previous, target.slice(48));
          previous = await policies.infer(observation, sitPolicy(trajectory.task, tick));
          interval.effort.set(servoCommand(previous));
          policyMilliseconds += performance.now() - policyStart;
          actual = advanceInterval(interval, trajectory.task, tick);
        }
        const wallMilliseconds = performance.now() - start;
        const physicsSteps = 4 * trajectory.policyInputs.length;
        maximumError = {};
        const end = { ...trajectory, tick: trajectory.policyInputs.length };
        verify(end, actual, dofs, 'position', feedbackPositionTolerance);
        verify(end, actual, dofs + nq, 'velocity', feedbackVelocityTolerance);
        console.log(JSON.stringify({
          feedbackReplay: trajectory.task, physicsSteps, wallMilliseconds, policyMilliseconds,
          realtimeFactor: physicsSteps * timestep * 1000 / wallMilliseconds, maximumError,
        }));
      }
      if (pairedMujoco) {
        assert.deepEqual(trajectories.map(trajectory => trajectory.task).sort(), ['sit', 'stand', 'walk'],
          'The paired MicroDuck comparison needs all three reference motions');
        assert(trajectories.every(trajectory => trajectory.policyInputs.length > 0),
          'Expected each reference motion to contain policy steps');
        assert(!pairedWarmStart || exerciseWarmStart, 'Warm paired replay needs a recorded acceleration seed for every frame');
        const controlPeriod = 4 * timestep;
        assert(!sampledRigArchive || rigHz * controlPeriod <= 1, 'Pose sampling exceeds the policy rate');
        // Both engines publish on identical integrated ticks, independent of timing noise.
        function publishAfterTick(tick) {
          if (!sampledRigArchive) return publishRig;
          return Math.floor((tick + 1) * controlPeriod * rigHz) > Math.floor(tick * controlPeriod * rigHz);
        }
        const extendedTicks = Math.round(feedbackSeconds / controlPeriod);
        if (durationFlag !== null) {
          assert(Number.isSafeInteger(extendedTicks) && Math.abs(extendedTicks * controlPeriod - feedbackSeconds) <= 1e-9,
            `--feedback-seconds must be a multiple of the ${controlPeriod} s policy period`);
          assert(trajectories.every(trajectory => extendedTicks >= trajectory.policyInputs.length),
            '--feedback-seconds must cover the full recorded policy trajectory for every motion');
        }
        const bytes = await readFile(pairedMujoco);
        assert.equal(createHash('sha256').update(bytes).digest('hex'), modelSha256, 'MuJoCo model does not match the capture');
        const vfs = new mu.MjVFS();
        let referenceModel, referenceData, poseData;
        try {
          vfs.addBuffer('reference.mjb', bytes);
          referenceModel = mu.MjModel.from_binary_path('reference.mjb', vfs);
          const { opt } = referenceModel;
          const enumValue = value => typeof value === 'number' ? value : value.value;
          assert.equal(enumValue(opt.solver), 2, 'Expected Newton');
          assert.equal(enumValue(opt.jacobian), 0, 'Expected a dense Jacobian');
          assert.equal(enumValue(opt.cone), 0, 'Expected a pyramidal friction cone');
          assert.equal(enumValue(opt.integrator), 0, 'Expected Euler integration');
          assert.equal(opt.timestep, timestep);
          assert.equal(opt.iterations, 24);
          assert.equal(opt.ls_iterations, 56);
          assert.equal(opt.tolerance, 1e-13);
          assert.equal(opt.ls_tolerance, 1e-13);
          const disableWarmStart = enumValue(mu.mjtDisableBit.mjDSBL_WARMSTART);
          assert(opt.disableflags & disableWarmStart, 'Reference capture must use cold starts');
          const scaledTolerance = JSON.parse(replaySolver.variable_names()).includes('scaledTolerance')
            ? replaySolver.read_values(JSON.stringify(['scaledTolerance']))[0] : 0;
          if (scaledTolerance > 0) assert.equal(scaledTolerance, opt.tolerance);
          console.log(JSON.stringify({
            pairedSettings: {
              solver:'dense Newton', integrator:'Euler', cone:'pyramidal', timestep, warmStart:pairedWarmStart,
              iterations:opt.iterations, lineIterations:opt.ls_iterations,
              mujocoTolerance:opt.tolerance, mujocoLineTolerance:opt.ls_tolerance,
              mujocoLineSearchArgument:opt.tolerance * opt.ls_tolerance,
              ...(scaledTolerance > 0 ? { rumocaScaledTolerance: scaledTolerance } : { rumocaGradientTolerance: 1e-10 }),
              rumocaLineSearchArgument:1e-26,
              rumocaLineSearchScale:'trace of the supplied mass block',
            },
          }));
          let warmStartEnabled;
          function configureWarmStart(enabled) {
            warmStartEnabled = enabled;
            opt.disableflags = enabled ? opt.disableflags & ~disableWarmStart : opt.disableflags | disableWarmStart;
            setWarmStart(replaySolver, enabled);
          }
          referenceData = new mu.MjData(referenceModel);
          // Match the body order consumed by Ocean Web's MicroDuck renderer.
          const rigBodies = publishRig ? ['trunk_base','yaw2roll','hip_l','upper_leg_left','leg',
            'ankle_left','neck','neck_pitch','yaw_roll_motion','jaw_soft','bearing_roll','hip_l_2',
            'upper_leg_right','leg_2','ankle_right'].map(name => referenceModel.body(name).id) : [];
          if (publishRig) poseData = new mu.MjData(referenceModel);
          function readMujocoRig(data, out) {
            // mj_step advances qpos after computing kinematics. Publish the integrated pose.
            mu.mj_kinematics(referenceModel,data);
            const position = data.xpos, rotation = data.xmat;
            for (const [i, body] of rigBodies.entries()) {
              out.set(position.subarray(3*body,3*body+3),12*i);
              out.set(rotation.subarray(9*body,9*body+9),12*i+3);
            }
          }
          if (scaledTolerance > 0) {
            if (intervalPlant) fixed(intervalPlant, ['substeps'], [1]);
            const steps = replaySolver.bind_outputs(JSON.stringify(indexed('solverSteps', 2)));
            for (const warmStart of exerciseWarmStart ? [false, true] : [false]) {
              configureWarmStart(warmStart);
              verifyNewtonIterations(referenceModel, referenceData, frames, index => {
                advance(packets[index], replaySource);
                return replaySolver.read_bound(steps);
              }, warmStart);
            }
            if (intervalPlant) fixed(intervalPlant, ['substeps'], [4]);
          }
          if (finiteArena) {
            const heightfield = referenceModel.geom_dataid[5];
            const start = referenceModel.hfield_adr[heightfield];
            assert.equal(referenceModel.hfield_nrow[heightfield], 65);
            assert.equal(referenceModel.hfield_ncol[heightfield], 65);
            assert.deepEqual(Array.from(referenceModel.hfield_size.slice(4 * heightfield, 4 * heightfield + 4)),
              [1.5, 1.5, 0.0001, 0.1]);
            configure([intervalPlant], indexed('terrain', 65, 65), referenceModel.hfield_data.slice(start, start + 65 * 65));
            configure([intervalPlant], ['finiteArena'], [1]);
            if (wallManifolds) {
              for (const [name, shape, values] of wallTopologyBindings(referenceModel, groundGeometry.meshes)) {
                configure([intervalPlant], indexed(name, ...shape), values);
              }
              configure([intervalPlant], ['wallManifolds'], [1]);
            }
          }
          configureWarmStart(pairedWarmStart);
          const median = values => values.toSorted((a,b)=>a-b).slice(2,4).reduce((sum,value)=>sum+value,0)/2;
          const slowerMotions = [];
          const belowRealtimeTarget = [];
          const divergentMotions = [];
          function verifyRecordedFeedback(end, reference, candidate) {
            verify(end, reference, 0, 'position', 1e-7);
            verify(end, reference, nq, 'velocity', 1e-6);
            verify(end, candidate, 0, 'position', feedbackPositionTolerance);
            verify(end, candidate, nq, 'velocity', feedbackVelocityTolerance);
          }
          function compareReseededWalk(samples) {
            const tolerances = { position: 1e-10, velocity: 1e-8, acceleration: 2e-6 };
            const maximumError = { position: 0, velocity: 0, acceleration: 0 };
            const peakContacts = { mujoco: 0, rumoca: 0 };
            const peakConstraintRows = { mujoco: 0, rumoca: 0 };
            let contactCountMismatches = 0;
            let constraintRowCountMismatches = 0;
            let firstCountMismatch = null;
            const advanceReseeded = stage(intervalPlant, intervalInputs,
              [...stateFields, ['contactCounts', 2], ['convergence']]);
            const nativeData = new mu.MjData(referenceModel);
            const nativeOutput = new Float64Array(2 * dofs + nq + 2);
            function advanceNative(sample) {
              nativeData.time = sample.time;
              nativeData.qpos.set(sample.state.subarray(0, nq));
              nativeData.qvel.set(sample.state.subarray(nq));
              nativeData.ctrl.set(sample.effort.subarray(0, hinges));
              nativeData.qacc_warmstart.set(sample.warm);
              mu.mj_step(referenceModel, nativeData);
              nativeOutput.set(nativeData.qacc);
              nativeOutput.set(nativeData.qpos, dofs);
              nativeOutput.set(nativeData.qvel, dofs + nq);
              nativeOutput[2 * dofs + nq] = nativeData.ncon;
              nativeOutput[2 * dofs + nq + 1] = nativeData.nefc;
              return nativeOutput;
            }
            function advanceRumoca(sample) {
              return advanceReseeded(sample.state, sample.effort, floorPose, sample.warm);
            }
            function recordError(name, expected, candidate, offset) {
              for (let lane = 0; lane < expected.length; lane++) {
                maximumError[name] = Math.max(maximumError[name], Math.abs(expected[lane] - candidate[offset + lane]));
              }
            }
            assert.equal(samples.length, 6000, 'The reseeded walk must cover all 6,000 physics steps');
            fixed(intervalPlant, ['substeps'], [1]);
            try {
              for (const [index, sample] of samples.entries()) {
                const native = advanceNative(sample);
                const nativePosition = native.subarray(dofs, dofs + nq);
                const nativeVelocity = native.subarray(dofs + nq, 2 * dofs + nq);
                const [nativeContacts, nativeRows] = native.subarray(2 * dofs + nq);
                assert.deepEqual(nativePosition, sample.positionNext, `MuJoCo reseeded position at step ${index + 1}`);
                assert.deepEqual(nativeVelocity, sample.velocityNext, `MuJoCo reseeded velocity at step ${index + 1}`);
                const actual = advanceRumoca(sample);
                assert.equal(actual.at(-1), 1, `Reseeded constraint solve did not converge at step ${index + 1}`);
                recordError('acceleration', native.subarray(0, dofs), actual, 0);
                recordError('position', nativePosition, actual, dofs);
                recordError('velocity', nativeVelocity, actual, dofs + nq);
                const [contacts, constraintRows] = actual.subarray(2 * dofs + nq);
                assert(Number.isSafeInteger(contacts) && contacts >= 0);
                assert(Number.isSafeInteger(constraintRows) && constraintRows >= 0);
                peakContacts.mujoco = Math.max(peakContacts.mujoco, nativeContacts);
                peakContacts.rumoca = Math.max(peakContacts.rumoca, contacts);
                peakConstraintRows.mujoco = Math.max(peakConstraintRows.mujoco, nativeRows);
                peakConstraintRows.rumoca = Math.max(peakConstraintRows.rumoca, constraintRows);
                contactCountMismatches += Number(contacts !== nativeContacts);
                constraintRowCountMismatches += Number(constraintRows !== nativeRows);
                if (!firstCountMismatch && (contacts !== nativeContacts || constraintRows !== nativeRows)) {
                  firstCountMismatch = { step: index + 1, mujoco: { contacts: nativeContacts, rows: nativeRows },
                    rumoca: { contacts, rows: constraintRows } };
                }
              }
              const trials = { mujoco: [], rumoca: [] };
              for (let trial = 0; trial < 6; trial++) {
                const order = trial % 2 ? [['mujoco', advanceNative], ['rumoca', advanceRumoca]]
                  : [['rumoca', advanceRumoca], ['mujoco', advanceNative]];
                for (const [engine, advanceStep] of order) {
                  if (engine === 'mujoco') mu.mj_resetData(referenceModel, nativeData);
                  const start = performance.now();
                  for (const sample of samples) advanceStep(sample);
                  trials[engine].push((performance.now() - start) * 1000 / samples.length);
                }
              }
              const parityPassed = Object.entries(tolerances).every(([field, tolerance]) => maximumError[field] <= tolerance);
              console.log(JSON.stringify({ reseededWalk: true, physicsSteps: samples.length, warmStart: true,
                peakContacts, peakConstraintRows, contactCountMismatches, constraintRowCountMismatches, firstCountMismatch,
                maximumError, tolerances, parityPassed, repetitions: 6, microsecondsPerStep: {
                  mujoco: median(trials.mujoco), rumoca: median(trials.rumoca),
                }, trials }));
              assert(parityPassed, 'Reseeded walk exceeded a position, velocity or acceleration tolerance');
            } finally {
              nativeData.delete();
              fixed(intervalPlant, ['substeps'], [4]);
            }
          }
          for (const trajectory of trajectories) {
            const i = frames.findIndex(frame => frame.task === trajectory.task && frame.tick === 0);
            assert(i >= 0, `Missing initial state for ${trajectory.task}`);
            const recordedTicks = trajectory.policyInputs.length;
            const timedTicks = durationFlag === null ? recordedTicks : extendedTicks;
            const expectedRig = new Float64Array(rigBodies.length * 12);
            let maxBodyPositionError = 0, maxRotationEntryError = 0, checkedPoses = 0;
            function checkRig(position, rig) {
              checkedPoses++;
              poseData.qpos.set(position);
              readMujocoRig(poseData,expectedRig);
              assert.equal(rig.length, expectedRig.length);
              for (let k=0; k<rig.length; k++) {
                const delta=Math.abs(rig[k]-expectedRig[k]);
                if (k%12<3) maxBodyPositionError=Math.max(maxBodyPositionError,delta);
                else maxRotationEntryError=Math.max(maxRotationEntryError,delta);
              }
              assert(maxBodyPositionError<=1e-12 && maxRotationEntryError<=1e-12,
                `Final body pose differs from forward kinematics at ${trajectory.task}`);
            }
            const packet = packets[i];
            let clocked;
            if (clockedArchive) {
              const parameters = {};
              for (const [name, values] of [['initialPosition', packet.state.subarray(0, nq)],
                ['initialVelocity', packet.velocity], ['initialAcceleration', packet.warm]]) {
                for (const [j, value] of values.entries()) parameters[name + '[' + (j+1) + ']'] = value;
              }
              clocked = await openStage(clockedArchive, 'clocked-' + trajectory.task, parameters);
            }
            function clockedTrial(verifyKernel = false) {
              clocked.reset();
              for (const [names, values] of clockedSettings) fixed(clocked, names, values);
              fixed(clocked, [...indexed('planeOrigin',3), ...indexed('planeNormal',3), 'margin'], floorPose);
              fixed(clocked, ['useWarmStart'], [Number(warmStartEnabled)]);
              const inputs = clocked.bind_inputs(JSON.stringify(indexed('control', hinges)));
              const outputs = clocked.bind_outputs(JSON.stringify(intervalOutputs.flatMap(field => indexed(...field))));
              let actual = clocked.read_bound(outputs);
              assert.deepEqual(actual.subarray(dofs, 2*dofs+nq), packet.state, 'Clocked initial position and velocity');
              const reference = verifyKernel ? {...packet, effort: new Float64Array(hinges+dofs)} : null;
              const iterationNames = JSON.stringify(indexed('solverSteps',2));
              const clockSteps = verifyKernel ? clocked.bind_outputs(iterationNames) : null;
              const kernelSteps = verifyKernel ? intervalPlant.bind_outputs(iterationNames) : null;
              return {
                state: () => [actual.subarray(dofs,dofs+nq), actual.subarray(dofs+nq,2*dofs+nq)],
                rig: () => samplePose(actual.subarray(dofs,dofs+7+hinges)),
                step(control,tick) {
                  clocked.write_bound(inputs, control);
                  if (verifyKernel && tick === 0) {
                    clocked.advance_to(controlPeriod/2);
                    assert.deepEqual(clocked.read_bound(outputs), actual, 'State changed before the first clock tick');
                  }
                  const start = performance.now();
                  clocked.advance_to((tick+1)*controlPeriod);
                  actual = clocked.read_bound(outputs);
                  times[3] += performance.now()-start;
                  assert.equal(actual.at(-1), 1, 'Clocked constraint solve did not converge');
                  if (verifyKernel) {
                    reference.effort.set(control);
                    const expected = advanceInterval(reference, trajectory.task, tick);
                    assert.deepEqual(actual, expected, 'Clocked state, warm start and contact forces at tick ' + tick);
                    assert.deepEqual(clocked.read_bound(clockSteps), intervalPlant.read_bound(kernelSteps),
                      'Clocked Newton iterations at tick ' + tick);
                    if (tick === 0) {
                      clocked.advance_to(clocked.time());
                      assert.deepEqual(clocked.read_bound(outputs), actual, 'Reading the clock boundary changed state');
                    }
                  }
                },
              };
            }
            function rumocaTrial() {
              if (clocked) return clockedTrial();
              const interval = { ...packets[i], effort: new Float64Array(hinges+dofs) };
              return {
                state: () => [interval.state.subarray(0,nq),interval.velocity],
                rig: () => samplePose ? samplePose(interval.state.subarray(0, 7 + hinges)) : interval.rig,
                step(control,tick) {
                  interval.effort.set(control);
                  advanceInterval(interval,trajectory.task,tick);
                },
              };
            }
            function mujocoTrial(physicsSamples) {
              const rig = publishRig ? new Float64Array(rigBodies.length * 12) : null;
              mu.mj_resetData(referenceModel,referenceData);
              referenceData.qpos.set(frames[i].position);
              referenceData.qvel.set(frames[i].velocity);
              if (pairedWarmStart) referenceData.qacc_warmstart.set(packets[i].warm);
              mu.mj_forward(referenceModel,referenceData);
              return {
                state: () => [referenceData.qpos,referenceData.qvel],
                rig: () => { readMujocoRig(referenceData, rig); return rig; },
                step(control) {
                  referenceData.ctrl.set(control);
                  const effort = physicsSamples ? Float64Array.from([...control, ...new Float64Array(dofs)]) : null;
                  for (let substep=0; substep<4; substep++) {
                    if (physicsSamples) {
                      const sample = {
                        time: referenceData.time,
                        state: Float64Array.from([...referenceData.qpos, ...referenceData.qvel]),
                        effort,
                        warm: Float64Array.from(referenceData.qacc_warmstart),
                      };
                      mu.mj_step(referenceModel,referenceData);
                      physicsSamples.push({ ...sample, positionNext: Float64Array.from(referenceData.qpos),
                        velocityNext: Float64Array.from(referenceData.qvel) });
                    } else {
                      mu.mj_step(referenceModel,referenceData);
                    }
                  }
                },
              };
            }
            async function run(makeTrial, ticks, capture = false, verifyRig = false) {
              const driver = makeTrial();
              const states = capture ? [] : null;
              let previous = zeroAction;
              let physicsMs = 0;
              times.fill(0);
              const start = performance.now();
              for (let tick = 0; tick < ticks; tick++) {
                const target = trajectory.policyInputs[Math.min(tick, recordedTicks - 1)];
                const [position,velocity] = driver.state();
                previous = await policies.infer(observe(position,velocity,previous,target.slice(48)),sitPolicy(trajectory.task,tick));
                const control = servoCommand(previous);
                const beforePhysics = performance.now();
                driver.step(control,tick);
                const rig = publishAfterTick(tick) ? driver.rig() : null;
                physicsMs += performance.now() - beforePhysics;
                if (verifyRig && rig) checkRig(driver.state()[0],rig);
                if (states) {
                  const [nextPosition, nextVelocity] = driver.state();
                  states.push([...nextPosition, ...nextVelocity]);
                }
              }
              const totalMs = performance.now() - start;
              const [position,velocity] = driver.state();
              const endpoint = [...position,...velocity];
              return { physicsMs,totalMs,endpoint,states, stages: makeTrial === rumocaTrial ? times.slice() : null };
            }
            if (clocked) {
              await run(() => clockedTrial(true), timedTicks);
              console.log(JSON.stringify({clockedEquivalence:trajectory.task, policyTicks:timedTicks,
                physicsSteps:4*timedTicks, warmStart:warmStartEnabled}));
            }
            const end = { ...trajectory,tick:recordedTicks };
            let recordedColdMaximumError;
            if (pairedWarmStart) {
              configureWarmStart(false);
              const coldReference = await run(mujocoTrial, recordedTicks);
              const coldCandidate = await run(rumocaTrial, recordedTicks);
              maximumError = {};
              verifyRecordedFeedback(end, coldReference.endpoint, coldCandidate.endpoint);
              recordedColdMaximumError = maximumError;
              configureWarmStart(true);
            }
            const capture = durationFlag !== null;
            const physicsSamples = reseededWalk && trajectory.task === 'walk' ? [] : null;
            const reference = await run(physicsSamples ? () => mujocoTrial(physicsSamples) : mujocoTrial, timedTicks, capture);
            if (physicsSamples) compareReseededWalk(physicsSamples);
            const candidate = await run(rumocaTrial, timedTicks, capture, publishRig);
            if (publishRig) assert(checkedPoses > 0, 'No poses sampled in the timed interval');
            maximumError = {};
            const recordedReference = reference.states?.[recordedTicks - 1] ?? reference.endpoint;
            const recordedCandidate = candidate.states?.[recordedTicks - 1] ?? candidate.endpoint;
            if (pairedWarmStart) {
              const warmEnd = { ...end, position: recordedReference.slice(0, nq), velocity: recordedReference.slice(nq) };
              verify(warmEnd, recordedCandidate, 0, 'position', feedbackPositionTolerance);
              verify(warmEnd, recordedCandidate, nq, 'velocity', feedbackVelocityTolerance);
            } else {
              verifyRecordedFeedback(end, recordedReference, recordedCandidate);
            }
            const expectedEndpoints = { mujoco: reference.endpoint, rumoca: candidate.endpoint };
            let extendedFeedback;
            if (capture) {
              extendedFeedback = {
                simulatedSeconds: timedTicks * controlPeriod,
                ...extendedFeedbackAccuracy(reference, candidate, nq),
              };
              if (!extendedFeedback.parityPassed) divergentMotions.push(trajectory.task);
            }
            const samples = { rumoca:[],mujoco:[] };
            const stageSamples = [];
            for (let trial=0; trial<6; trial++) {
              const order = trial%2 ? [['mujoco',mujocoTrial],['rumoca',rumocaTrial]]
                : [['rumoca',rumocaTrial],['mujoco',mujocoTrial]];
              for (const [engine,driver] of order) {
                const {physicsMs,totalMs,stages,endpoint} = await run(driver, timedTicks);
                assert.deepEqual(endpoint, expectedEndpoints[engine],
                  `${engine} ${trajectory.task} trial ${trial + 1} did not reproduce its verified endpoint`);
                samples[engine].push({physicsMs,totalMs});
                if (stages) stageSamples.push(stages);
              }
            }
            const physicsSteps = timedTicks * 4;
            const summarize = results => {
              const feedbackMilliseconds = median(results.map(result => result.totalMs));
              return {
                physicsMicrosecondsPerStep: median(results.map(result => 1000 * result.physicsMs / physicsSteps)),
                feedbackMilliseconds,
                feedbackRealtimeFactor: 1000 * timestep * physicsSteps / feedbackMilliseconds,
              };
            };
            const speedup = {
              physics: median(samples.mujoco.map((sample, trial) => sample.physicsMs / samples.rumoca[trial].physicsMs)),
              feedback: median(samples.mujoco.map((sample, trial) => sample.totalMs / samples.rumoca[trial].totalMs)),
            };
            if (!(speedup.physics > 1 && speedup.feedback > 1)) slowerMotions.push(trajectory.task);
            const rumoca = summarize(samples.rumoca);
            if (minimumRealtime && !(rumoca.feedbackRealtimeFactor >= minimumRealtime)) {
              belowRealtimeTarget.push(`${trajectory.task} ${rumoca.feedbackRealtimeFactor.toFixed(2)}×`);
            }
            console.log(JSON.stringify({
              pairedFeedback:trajectory.task, physicsSteps, repetitions:6, warmStart:pairedWarmStart,
              ...(clocked && {rumocaEntryPoint: 'fmi3DoStep'}),
              rumoca:{
                ...rumoca,
                medianStageMicrosecondsPerStep: intervalPlant ? {
                  completePhysics: median(stageSamples.map(t => 1000 * t[3] / physicsSteps)),
                } : {
                  inertiaAndFreeMotion: median(stageSamples.map(t => 1000 * (t[0] + t[1]) / physicsSteps)),
                  ...(groundStep ? {
                    groundSolveAndIntegration: median(stageSamples.map(t => 1000 * t[3] / physicsSteps)),
                  } : {
                    groundContactsAndAssembly: median(stageSamples.map(t => 1000 * t[2] / physicsSteps)),
                    constraintSolveAndIntegration: median(stageSamples.map(t => 1000 * t[3] / physicsSteps)),
                  }),
                },
              },
              mujoco:summarize(samples.mujoco), speedup, maximumError, samples,
              ...(publishRig && { rig: { checkedTicks:checkedPoses, bodies:rigBodies.length,
                samplesPerSimulatedSecond: sampledRigArchive ? rigHz : 1 / controlPeriod,
                maxPositionEntryErrorMeters:maxBodyPositionError, maxRotationEntryError } }),
              ...(recordedColdMaximumError && { recordedColdMaximumError }),
              ...(extendedFeedback && { extendedFeedback }),
            }));
          }
          assert.equal(divergentMotions.length, 0,
            `Extended feedback parity failed for ${divergentMotions.join(', ')}. Maximum coordinate error must be at most ${feedbackPositionTolerance} in position and ${feedbackVelocityTolerance} in velocity.`);
          assert.equal(belowRealtimeTarget.length, 0,
            `Below ${minimumRealtime}× real time with policy feedback: ${belowRealtimeTarget.join(', ')}`);
          if (requireFaster) {
            assert.equal(slowerMotions.length, 0,
              `Rumoca must lead in paired physics and feedback time for every motion. Slower motions: ${slowerMotions.join(', ')}`);
          }
        } finally {
          poseData?.delete();
          referenceData?.delete();
          referenceModel?.delete();
          vfs.delete();
          setWarmStart(replaySolver, true);
        }
      }
    }
    if (plane && frames.every(frame => frame.intervalPositionNext && frame.intervalVelocityNext)) {
      assert(packets.every(packet => packet.effort.subarray(hinges).every(value => value === 0)),
        'The continuous replay expects servo commands without additional joint effort');
      maximumError = {};
      for (const [i, frame] of frames.entries()) {
        const actual = advanceInterval({...packets[i]}, frame.task, frame.tick);
        verify(frame, actual, dofs, 'intervalPositionNext', 1e-8);
        verify(frame, actual, dofs + nq, 'intervalVelocityNext', 1e-7);
      }
      console.log(JSON.stringify({ controlIntervals: frames.length, substepsPerInterval: 4, maximumError }));
    }
    if (plane && trajectories?.length) {
      for (const trajectory of trajectories) {
        const i = frames.findIndex(frame => frame.task === trajectory.task && frame.tick === 0);
        assert(i >= 0, `Missing initial state for ${trajectory.task}`);
        const interval = { ...packets[i], effort: new Float64Array(hinges + dofs) };
        let actual;
        const start = performance.now();
        for (const [tick, control] of trajectory.controls.entries()) {
          assert.equal(control.length, hinges);
          interval.effort.set(control);
          actual = advanceInterval(interval, trajectory.task, tick);
        }
        const wallMilliseconds = performance.now() - start;
        const physicsSteps = 4 * trajectory.controls.length;
        maximumError = {};
        const end = { ...trajectory, tick: trajectory.controls.length };
        verify(end, actual, dofs, 'position', 1e-7);
        verify(end, actual, dofs + nq, 'velocity', 1e-6);
        console.log(JSON.stringify({
          continuousReplay: trajectory.task, physicsSteps, wallMilliseconds,
          realtimeFactor: physicsSteps * timestep * 1000 / wallMilliseconds, maximumError,
        }));
      }
    }
    if (benchmark) {
      if (intervalPlant) fixed(intervalPlant, ['substeps'], [1]);
      const solves = 10 * frames.length;
      const samples = new Map(modes.map(mode => [mode, []]));
      function timePass({ source, warmStart }) {
        setWarmStart(solverFor(source), warmStart);
        times.fill(0);
        for (let i = 0; i < solves; i++) advance(packets[i % frames.length], source);
        const stages = labels.map((_, index) => times[index] * 1000 / solves);
        return { total: stages.reduce((sum, time) => sum + time, 0), stages };
      }
      modes.forEach(timePass);
      for (let round = 0; round < 6; round++) {
        const order = round % 2 ? [...modes].reverse() : modes;
        for (const mode of order) samples.get(mode).push(timePass(mode));
      }
      for (const [{ source, warmStart }, trials] of samples) {
        const median = values => {
          const ordered = [...values].sort((left, right) => left - right);
          return (ordered[2] + ordered[3]) / 2;
        };
        let stageNames = labels;
        if (source === 'fused') stageNames = [null, 'inertial tree and free motion', ...labels.slice(2)];
        if (source === 'fused-rows') stageNames = [null, 'inertial tree, motion and assembly', null, labels[3]];
        const computedContacts = ['floor-manifolds', 'ground-rows', 'ground-and-step', 'control-interval'].includes(source);
        if (computedContacts) stageNames = [null, 'inertial tree and free motion', 'ground manifolds and assembly', labels[3]];
        if (source === 'ground-and-step') {
          stageNames = [null, 'inertial tree and free motion', null, 'ground contacts, solve and integration'];
        }
        if (source === 'control-interval') stageNames = [null, null, null, 'complete physics'];
        console.log(JSON.stringify({
          workload: computedContacts ? 'partitioned articulated plant with computed ground manifolds'
            : 'partitioned articulated plant with recorded contact manifolds',
          source, warmStart, solvesPerTrial: solves, trials: trials.map(trial => trial.total),
          medianMicrosecondsPerStep: median(trials.map(trial => trial.total)),
          medianStages: Object.fromEntries(stageNames.flatMap((label, index) =>
            label ? [[label, median(trials.map(trial => trial.stages[index]))]] : [])),
        }));
      }
    }
  } finally {
    await policies?.close();
    for (const component of sessions.reverse()) component.free();
  }
}
