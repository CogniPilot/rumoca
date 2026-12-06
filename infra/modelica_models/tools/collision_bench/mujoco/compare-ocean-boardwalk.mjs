// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {parseArgs} from 'node:util';

import boardwalk from './build-boardwalk-reference.cjs';
import {jawCalibration, viewerBodies} from './ocean-microduck-jaw.mjs';

const tickSeconds = 0.02;
const stepSeconds = 0.005;
const substeps = 4;
const pelvisFallHeight = 0.06;
const policySha256 = 'ce894d30b3343036d499bfac1102bdaa58d59a21c1b58401ecb70fb6a2f63e0a';

function configuration() {
  const mandatory = ['glb', 'pollen-mjlab', 'reference', 'mujoco', 'microduck-web', 'jco',
    'system', 'single-step', 'signals', 'hulls', 'ort', 'policy', 'output'];
  const {values} = parseArgs({options: {
    ...Object.fromEntries(mandatory.map(key => [key, {type: 'string'}])),
    ticks: {type: 'string', default: '279'},
    warmup: {type: 'string', default: '50'},
    pairs: {type: 'string', default: '8'},
    'deck-only': {type: 'boolean'},
  }});
  for (const key of mandatory) {
    assert(values[key], 'Missing --' + key + ' (see the boardwalk benchmark in README.md)');
    values[key] = resolve(values[key]);
  }
  for (const key of ['ticks', 'warmup', 'pairs']) {
    values[key] = Number(values[key]);
    assert(Number.isSafeInteger(values[key]) && values[key] >= 0, '--' + key + ' must be a nonnegative integer');
  }
  assert(values.ticks > values.warmup && values.pairs > 0);
  return values;
}

function names(field, ...shape) {
  let indices = [[]];
  for (const size of shape) {
    indices = indices.flatMap(prefix => Array.from({length: size}, (_, i) => [...prefix, i + 1]));
  }
  return indices.map(index => index.length ? `${field}[${index.join(',')}]` : field);
}

const commandInputs = [
  ...names('previousPolicyAction', 14), 'forwardVelocity', 'lateralVelocity', 'steeringRate',
  ...names('previousCommand', 3), ...names('previousPositionCommand', 15), 'hasPreviousPositionCommand',
];
const positionOutputs = [...names('positionCommand', 15), ...names('filteredCommand', 3)];
const dryInputs = ['gripActive', 'waterHeight', ...names('waterVelocity', 3)];
const dryValues = Float64Array.of(0, -1000, 0, 0, 0);

function read(model, keys) {
  return Array.from(model.read_values(JSON.stringify(keys)));
}

function bindInputs(model, keys) {
  const binding = model.bind_inputs(JSON.stringify(keys));
  return values => model.write_bound(binding, values);
}

function bindOutputs(model, keys) {
  const binding = model.bind_outputs(JSON.stringify(keys));
  return () => model.read_bound(binding);
}

async function fmiLoader(config) {
  const {buildFmu, writeBuildFiles} = await import(pathToFileURL(join(config['microduck-web'], 'scripts/build-fmu.mjs')));
  const {openFmuSession} = await import(pathToFileURL(join(config['microduck-web'], 'site/fmu-session.js')));
  return async (archive, label, parameters = {}) => {
    const folder = join(config.output, label);
    const {index, files} = await buildFmu(await readFile(archive), {jco: config.jco});
    await writeBuildFiles(folder, files);
    return openFmuSession({
      index, parameters, base: pathToFileURL(folder + '/'),
      fetch: async url => new Response(await readFile(new URL(url))),
    });
  };
}

async function policyRunner(config) {
  const directory = config.ort;
  const ort = await import(pathToFileURL(join(directory, 'ort.js')));
  ort.env.wasm.numThreads = 1;
  ort.env.wasm.wasmPaths = {mjs: pathToFileURL(join(directory, 'ort-wasm-simd-threaded.js')).href};
  ort.env.wasm.wasmBinary = await readFile(join(directory, 'ort-wasm-simd-threaded.wasm'));
  const policy = await readFile(config.policy);
  assert.equal(createHash('sha256').update(policy).digest('hex'), policySha256);
  const session = await ort.InferenceSession.create(policy, {executionProviders: ['wasm']});
  const input = new ort.Tensor('float32', new Float32Array(61), [1, 61]);
  return {
    run: async observation => {
      input.data.set(observation);
      const next = await session.run({[session.inputNames[0]]: input});
      return Float64Array.from(next[session.outputNames[0]].data);
    },
    free: () => session.release(),
  };
}

function initialCalibration(system) {
  const origin = read(system, names('plant.boardwalkOrigin', 3));
  const position = read(system, names('plant.position', 22)).map((value, i) => i < 3 ? value - origin[i] : value);
  const velocity = read(system, names('plant.velocity', 21));
  const bodyPosition = read(system, names('bodyPosition', 15, 3)).map((value, i) => value - origin[i % 3]);
  const bodyRotation = read(system, names('bodyRotation', 15, 3, 3));
  const offset = read(system, ['jointPosition[10]'])[0] - position[16];
  const setJaw = bindInputs(system, ['action[10]']);
  const range = [-1, 1].map(action => {
    setJaw(Float64Array.of(action));
    return read(system, ['commandedPosition[10]'])[0] - offset;
  });
  setJaw(Float64Array.of(-1));
  const jaw = jawCalibration({
    position: read(system, names('plant.rig.mountPosition', 15, 3)).slice(27, 30),
    rotation: read(system, names('plant.rig.mountRotation', 15, 3, 3)).slice(81, 90),
    axis: read(system, names('plant.rig.axis', 15, 3)).slice(27, 30),
    armature: read(system, ['plant.rig.armature[10]'])[0],
    spatial: read(system, names('plant.rig.spatialInertia', 16, 6, 6)),
    range, gravity: read(system, names('plant.gravity', 3)),
  });
  return {origin, position, velocity, bodyPosition, bodyRotation, jaw};
}

function modelicaState(get, origin) {
  const view = get();
  assert.equal(view[65], 1, 'Modelica reported a failed contact solve');
  return {
    position: Array.from(view.slice(0, 22), (value, i) => i < 3 ? value - origin[i] : value),
    velocity: Array.from(view.slice(22, 43)),
    acceleration: Array.from(view.slice(43, 64)),
    contacts: view[64],
  };
}

function stateOutputKeys(prefix) {
  return [...names(prefix + 'position', 22), ...names(prefix + 'velocity', 21),
    ...names(prefix + 'acceleration', 21), prefix + 'contactCount', prefix + 'solverConverged'];
}

function modelicaEngine(system, calibration) {
  let setControls, setAction, getObservation, getTarget, getState;
  return {
    reset() {
      system.reset();
      setControls = bindInputs(system, commandInputs);
      setAction = bindInputs(system, [...names('policyAction', 14), 'action[10]']);
      getObservation = bindOutputs(system, names('policyObservation', 61));
      getTarget = bindOutputs(system, positionOutputs);
      getState = bindOutputs(system, stateOutputKeys('plant.'));
      bindInputs(system, dryInputs)(dryValues);
    },
    observe(controls) { setControls(controls); return getObservation(); },
    command(action, jawAction) { setAction(Float64Array.of(...action, jawAction)); return getTarget(); },
    step(tick) { system.advance_to((tick + 1) * tickSeconds); },
    state() { return modelicaState(getState, calibration.origin); },
  };
}

function copyMuJoCo(data) {
  return {position: Array.from(data.qpos), velocity: Array.from(data.qvel),
    acceleration: Array.from(data.qacc), contacts: data.ncon};
}

function applyMotorTargets(data, calibration, target, jawAction) {
  data.ctrl.set(target);
  data.ctrl[9] = calibration.jaw.range[jawAction > 0 ? 1 : 0];
}

function mujocoEngine(mj, model, data, signals, calibration) {
  let setControls, setAction, getObservation, getTarget;
  return {
    reset() {
      signals.reset();
      setControls = bindInputs(signals, [...names('position', 22), ...names('velocity', 21), ...commandInputs]);
      setAction = bindInputs(signals, names('policyAction', 14));
      getObservation = bindOutputs(signals, names('policyObservation', 61));
      getTarget = bindOutputs(signals, positionOutputs);
      mj.mj_resetData(model, data);
      data.qpos.set(calibration.position);
      data.qvel.set(calibration.velocity);
      mj.mj_forward(model, data);
    },
    observe(controls) {
      setControls(Float64Array.of(...data.qpos, ...data.qvel, ...controls));
      return getObservation();
    },
    command(action, jawAction) {
      setAction(action);
      const target = getTarget();
      applyMotorTargets(data, calibration, target.subarray(0, 15), jawAction);
      return target;
    },
    step() { for (let step = 0; step < substeps; step++) mj.mj_step(model, data); },
    state() { return copyMuJoCo(data); },
  };
}

async function runClosedLoop(engine, policy, config) {
  engine.reset();
  const rows = [];
  const commands = [];
  const totals = {observationMs: 0, inferenceMs: 0, commandMs: 0, physicsMs: 0, readbackMs: 0};
  let previousAction = new Float64Array(14);
  let previousCommand = new Float64Array(3);
  let previousPosition = new Float64Array(15);
  let initialObservation;
  for (let tick = 0; tick < config.ticks; tick++) {
    const forward = tick < 9 ? 0 : 0.3;
    const jawAction = tick >= 30 && tick < 120 ? 1 : -1;
    const start = performance.now();
    const observation = engine.observe(Float64Array.of(...previousAction, forward, 0, 0, ...previousCommand,
      ...previousPosition, Number(tick > 0)));
    const observed = performance.now();
    if (tick === 0) initialObservation = Array.from(observation);
    previousAction = await policy.run(observation);
    const inferred = performance.now();
    const target = engine.command(previousAction, jawAction);
    previousPosition = target.slice(0, 15);
    previousCommand = target.slice(15, 18);
    const commanded = performance.now();
    engine.step(tick);
    const stepped = performance.now();
    const state = engine.state();
    const readback = performance.now();
    if (tick >= config.warmup) {
      totals.observationMs += observed - start;
      totals.inferenceMs += inferred - observed;
      totals.commandMs += commanded - inferred;
      totals.physicsMs += stepped - commanded;
      totals.readbackMs += readback - stepped;
    }
    assert(state.position.every(Number.isFinite) && state.velocity.every(Number.isFinite), 'Non-finite state at tick ' + tick);
    rows.push(state);
    commands.push({positions: previousPosition, jawAction});
  }
  const means = Object.fromEntries(Object.entries(totals).map(([key, sum]) => [key, sum / (config.ticks - config.warmup)]));
  return {rows, commands, initialObservation, means};
}

function maximumDifference(a, b) {
  return Math.max(...a.map((value, i) => Math.abs(value - b[i])));
}

function compareState(a, b) {
  const q = a.position;
  const v = b.position;
  const sign = q.slice(3, 7).reduce((sum, x, i) => sum + x * v[i + 3], 0) >= 0 ? 1 : -1;
  const quaternionGap = Math.hypot(...q.slice(3, 7).map((value, i) => value - sign * v[i + 3]));
  return {
    trunkMeters: Math.hypot(...q.slice(0, 3).map((value, i) => value - v[i])),
    trunkRotationRad: 4 * Math.asin(Math.min(1, quaternionGap / 2)),
    maxHingeRad: maximumDifference(q.slice(7), v.slice(7)),
    jawRad: Math.abs(q[16] - v[16]),
    maxLinearMps: maximumDifference(a.velocity.slice(0, 3), b.velocity.slice(0, 3)),
    maxAngularRadps: maximumDifference(a.velocity.slice(3, 6), b.velocity.slice(3, 6)),
    maxHingeRadps: maximumDifference(a.velocity.slice(6), b.velocity.slice(6)),
    contacts: [a.contacts, b.contacts],
  };
}

function firstIndex(values, pred) {
  const index = values.findIndex(pred);
  return index < 0 ? null : index + 1;
}

function compareTrace(rumoca, mujoco) {
  const delta = rumoca.map((state, i) => compareState(state, mujoco[i]));
  const peak = key => Math.max(...delta.map(row => row[key]));
  return {
    final: delta.at(-1), maxTrunkMeters: peak('trunkMeters'), maxHingeRad: peak('maxHingeRad'),
    maxJawRad: peak('jawRad'),
    firstContactMismatchTick: firstIndex(delta, row => row.contacts[0] !== row.contacts[1]),
    rumocaFallTick: firstIndex(rumoca, row => row.position[2] < pelvisFallHeight),
    mujocoFallTick: firstIndex(mujoco, row => row.position[2] < pelvisFallHeight),
    rumocaEndpoint: rumoca.at(-1).position.slice(0, 3),
    mujocoEndpoint: mujoco.at(-1).position.slice(0, 3),
  };
}

function median(values) {
  const sorted = values.toSorted((a, b) => a - b);
  const middle = Math.floor(sorted.length / 2);
  return sorted.length % 2 ? sorted[middle] : (sorted[middle - 1] + sorted[middle]) / 2;
}

function medianTimes(samples) {
  const result = Object.fromEntries(Object.keys(samples[0]).map(key => [key, median(samples.map(item => item[key]))]));
  result.totalMs = median(samples.map(item => Object.values(item).reduce((sum, value) => sum + value, 0)));
  result.physicsRealtime = 20 / result.physicsMs;
  result.totalRealtime = 20 / result.totalMs;
  return result;
}

async function compareFirstStep(openFmi, config, hulls, calibration, mj, model, data, command) {
  const initial = {
    ...Object.fromEntries(Object.entries(hulls).map(([name, value]) => [name.slice(6), value])),
    ...Object.fromEntries(names('boardwalkOrigin', 3).map(key => [key, 0])),
    ...Object.fromEntries(names('initialPosition', 22).map((key, i) => [key, calibration.position[i]])),
    ...Object.fromEntries(names('initialVelocity', 21).map((key, i) => [key, calibration.velocity[i]])),
  };
  const single = await openFmi(config['single-step'], 'single-step', initial);
  try {
    assert.equal(read(single, ['physicsStepsPerTick'])[0], 1);
    bindInputs(single, dryInputs)(dryValues);
    bindInputs(single, [...names('policyPosition', 15), 'action[10]'])(
      Float64Array.of(...command.positions, command.jawAction));
    const getState = bindOutputs(single, stateOutputKeys(''));
    const entry = modelicaState(getState, [0, 0, 0]);
    assert.deepEqual(entry.position, calibration.position);
    assert.deepEqual(entry.velocity, calibration.velocity);
    single.advance_to(stepSeconds);
    const next = modelicaState(getState, [0, 0, 0]);
    assert.notDeepEqual(next.position, entry.position, 'Export the standalone plant with a structural one-substep clock');
    applyMotorTargets(data, calibration, command.positions, command.jawAction);
    mj.mj_step(model, data);
    const reference = copyMuJoCo(data);
    return {rumoca: next, mujoco: reference, delta: compareState(next, reference)};
  } finally { single.free(); }
}

async function main() {
  const config = configuration();
  await mkdir(config.output, {recursive: true});
  const hulls = JSON.parse(await readFile(config.hulls, 'utf8'));
  assert(Object.keys(hulls).every(name => name.startsWith('plant.')), 'Use pack-ocean-microduck-hulls.mjs to prepare the hull bindings');
  const openFmi = await fmiLoader(config);
  const system = await openFmi(config.system, 'system', hulls);
  const signals = await openFmi(config.signals, 'signals');
  const calibration = initialCalibration(system);
  const mjb = join(config.output, 'boardwalk.mjb');
  const fixture = await boardwalk.buildBoardwalkReference({
    glb: config.glb, robot: config['pollen-mjlab'], mujoco: config.mujoco, pinned: config.reference, output: mjb,
    jaw: calibration.jaw, deckOnly: config['deck-only'],
  });
  const {default: loadMuJoCo} = await import(pathToFileURL(join(config.mujoco, 'mujoco.js')));
  const mj = await loadMuJoCo();
  const vfs = new mj.MjVFS();
  vfs.addBuffer('boardwalk.mjb', await readFile(mjb));
  const model = mj.MjModel.from_binary_path('boardwalk.mjb', vfs);
  vfs.delete();
  assert.equal(model.opt.timestep, stepSeconds);
  const data = new mj.MjData(model);
  const policy = await policyRunner(config);
  const engines = {rumoca: modelicaEngine(system, calibration), mujoco: mujocoEngine(mj, model, data, signals, calibration)};
  try {
    engines.mujoco.reset();
    const q0 = engines.mujoco.state();
    assert.deepEqual(q0.position, calibration.position);
    assert.deepEqual(q0.velocity, calibration.velocity);
    const positions = viewerBodies.flatMap(body => Array.from(data.xpos.slice(body * 3, body * 3 + 3)));
    const rotations = viewerBodies.flatMap(body => Array.from(data.xmat.slice(body * 9, body * 9 + 9)));
    const initial = {positionMeters: maximumDifference(positions, calibration.bodyPosition),
      rotationMatrix: maximumDifference(rotations, calibration.bodyRotation)};
    const warm = {};
    for (const engine of ['rumoca', 'mujoco']) warm[engine] = await runClosedLoop(engines[engine], policy, config);
    assert.deepEqual(warm.rumoca.initialObservation, warm.mujoco.initialObservation);
    assert.deepEqual(warm.rumoca.commands[0], warm.mujoco.commands[0]);
    const closedLoop = compareTrace(warm.rumoca.rows, warm.mujoco.rows);
    const samples = [];
    for (let pair = 0; pair < config.pairs; pair++) {
      const values = {};
      for (const engine of pair % 2 ? ['mujoco', 'rumoca'] : ['rumoca', 'mujoco']) {
        const trial = await runClosedLoop(engines[engine], policy, config);
        assert.deepEqual(trial.rows, warm[engine].rows, 'Repeated walk changed for ' + engine);
        values[engine] = trial.means;
      }
      samples.push(values);
    }
    engines.mujoco.reset();
    const firstStep = await compareFirstStep(openFmi, config, hulls, calibration, mj, model, data, warm.rumoca.commands[0]);
    engines.mujoco.reset();
    const sharedRows = warm.rumoca.commands.map(({positions, jawAction}) => {
      applyMotorTargets(data, calibration, positions, jawAction);
      engines.mujoco.step();
      return engines.mujoco.state();
    });
    const report = {
      fixture, initial, firstStep, closedLoop, sharedPositionTargets: compareTrace(warm.rumoca.rows, sharedRows),
      timing: {node: process.version, tickSeconds, stepSeconds, policySha256, warmupTicks: config.warmup,
        measuredTicks: config.ticks - config.warmup, pairs: config.pairs, samples,
        rumoca: medianTimes(samples.map(pair => pair.rumoca)),
        mujoco: medianTimes(samples.map(pair => pair.mujoco)),
        pairedPhysicsRatio: median(samples.map(({rumoca, mujoco}) => rumoca.physicsMs / mujoco.physicsMs))},
    };
    await writeFile(join(config.output, 'report.json'), JSON.stringify(report, null, 2));
    console.log(JSON.stringify(report));
  } finally {
    await policy.free();
    data.delete(); model.delete(); system.free(); signals.free();
  }
}

await main();
