// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {parseArgs} from 'node:util';

import boardwalk from './build-boardwalk-reference.cjs';
import {verificationTicks, verifyParity, verifyRetainedSpeed, verifySpeed} from './ocean-boardwalk-gate.mjs';
import {jawCalibration, viewerBodies} from './ocean-microduck-jaw.mjs';

const tickSeconds = 0.02;
const stepSeconds = 0.005;
const substeps = 4;
const pelvisFallHeight = 0.06;
const policySha256 = 'ce894d30b3343036d499bfac1102bdaa58d59a21c1b58401ecb70fb6a2f63e0a';

function configuration() {
  const mandatory = ['glb', 'pollen-mjlab', 'reference', 'mujoco', 'microduck-web', 'jco',
    'system', 'single-step', 'signals', 'ort', 'policy', 'output'];
  const {values} = parseArgs({options: {
    ...Object.fromEntries(mandatory.map(key => [key, {type: 'string'}])),
    ticks: {type: 'string', default: '279'},
    warmup: {type: 'string', default: '50'},
    pairs: {type: 'string', default: '8'},
    gate: {type: 'string', default: 'diagnostic'},
    'compare-system': {type: 'string'},
    'baseline-system': {type: 'string'},
    'baseline-signals': {type: 'string'},
    'deck-only': {type: 'boolean'},
    hulls: {type: 'string'},
    'solid-planks': {type: 'boolean'},
    'constraint-dry-friction': {type: 'boolean'},
    'constraint-joint-limits': {type: 'boolean'},
    'sparse-inertia': {type: 'boolean'},
  }});
  for (const key of mandatory) {
    assert(values[key], 'Missing --' + key + ' (see the boardwalk benchmark in README.md)');
    values[key] = resolve(values[key]);
  }
  assert(Boolean(values.hulls) !== Boolean(values['solid-planks']),
    'Supply --hulls FILE or build the solid geometry from the paired reference with --solid-planks');
  values.hulls = values.hulls ? resolve(values.hulls) : join(values.output, 'solid-plank-hulls.json');
  for (const key of ['ticks', 'warmup', 'pairs']) {
    values[key] = Number(values[key]);
    assert(Number.isSafeInteger(values[key]) && values[key] >= 0, '--' + key + ' must be a nonnegative integer');
  }
  assert(values.ticks > values.warmup && values.pairs > 0);
  assert(['diagnostic', 'parity', 'faster'].includes(values.gate), 'Use --gate diagnostic, parity, or faster');
  if (values['compare-system']) {
    assert.equal(values.gate, 'diagnostic', 'Use --gate diagnostic to compare two Rumoca builds');
    values['compare-system'] = resolve(values['compare-system']);
  }
  if (values['baseline-system'] || values['baseline-signals']) {
    assert.equal(values.gate, 'faster', 'The historical regression check requires the strict MuJoCo speed gate');
    for (const key of ['baseline-system', 'baseline-signals']) {
      assert(values[key], 'The historical replay needs --' + key);
      values[key] = resolve(values[key]);
    }
  }
  if (values.gate !== 'diagnostic') assert(values.ticks >= verificationTicks && !values['deck-only']);
  if (values.gate === 'faster') assert(values.pairs >= 8 && values.warmup >= 50);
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
const solverParameters = {
  useSolidPlankContacts: 'solid-planks',
  useConstraintDryFriction: 'constraint-dry-friction',
  useConstraintJointLimits: 'constraint-joint-limits',
  useSparseInertia: 'sparse-inertia',
};

function read(model, keys) {
  return Array.from(model.read_values(JSON.stringify(keys)));
}

function sha256(bytes) { return createHash('sha256').update(bytes).digest('hex'); }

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
  const built = new Map();
  async function stage(archive, label) {
    if (!built.has(archive)) {
      const folder = join(config.output, label);
      const {index, files} = await buildFmu(await readFile(archive), {jco: config.jco});
      await writeBuildFiles(folder, files);
      built.set(archive, {index, folder});
    }
    return built.get(archive);
  }
  async function open(archive, label, parameters = {}, plantPrefix = null, effective = {}) {
    const {index, folder} = await stage(archive, label);
    const settings = plantPrefix === null ? [] : Object.entries(solverParameters).map(([field, option]) => {
      const name = plantPrefix + field;
      const parameter = index.variables.find(variable => variable.name === name);
      const enable = config[option];
      assert(!enable || parameter, `The FMU needs ${name} for --${option}`);
      return {field, name, parameter, enable};
    });
    const overrides = Object.fromEntries(settings.filter(({enable, parameter}) =>
      enable && parameter.causality === 'parameter').map(({name}) => [name, true]));
    const session = await openFmuSession({
      index, parameters: {...parameters, ...overrides}, base: pathToFileURL(folder + '/'),
      fetch: async url => new Response(await readFile(new URL(url))),
    });
    try {
      for (const {field, name, parameter, enable} of settings) {
        if (!parameter) continue;
        effective[field] = read(session, [name])[0] === 1;
        assert(!enable || effective[field], `Requested ${name}=true, but the initialized FMU reports false`);
      }
    } catch (error) {
      session.free();
      throw error;
    }
    return session;
  }
  return {stage, open};
}

async function policyRunner(config) {
  const directory = config.ort;
  const ort = await import(pathToFileURL(join(directory, 'ort.js')));
  ort.env.wasm.numThreads = 1;
  ort.env.wasm.wasmPaths = {mjs: pathToFileURL(join(directory, 'ort-wasm-simd-threaded.js')).href};
  ort.env.wasm.wasmBinary = await readFile(join(directory, 'ort-wasm-simd-threaded.wasm'));
  const policy = await readFile(config.policy);
  assert.equal(sha256(policy), policySha256);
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

const rigDimensions = {
  mountPosition: [15, 3], mountRotation: [15, 3, 3], axis: [15, 3], armature: [15], spatialInertia: [16, 6, 6],
};

function readRig(get, prefix) {
  return Object.fromEntries(Object.entries(rigDimensions).map(([field, shape]) => [field, get(prefix + 'rig.' + field, shape)]));
}

function readRuntimeRig(model, prefix) {
  return readRig((name, shape) => read(model, names(name, ...shape)), prefix);
}

function readRigStarts(index) {
  return readRig((name, shape) => {
    const value = index.variables.find(variable => variable.name === name);
    assert(value?.causality === 'parameter' && value.initial === 'exact' && value.type === 'Float64',
      'The solid plant FMU needs an exact Float64 parameter for ' + name);
    assert.deepEqual(value.dimensions, shape, name);
    const count = shape.reduce((n, size) => n * size, 1);
    assert(Array.isArray(value.start) && (value.start.length === count || value.start.length === 1)
      && value.start.every(Number.isFinite), 'The plant FMU needs the entire exact starting array for ' + name);
    return value.start.length === 1 ? Array(count).fill(value.start[0]) : value.start;
  }, 'plant.');
}

function calibratedJaw(rig, range, gravity) {
  return jawCalibration({
    position: rig.mountPosition.slice(27, 30), rotation: rig.mountRotation.slice(81, 90),
    axis: rig.axis.slice(27, 30), armature: rig.armature[9], spatial: rig.spatialInertia,
    range, gravity,
  });
}

function initialCalibration(system) {
  const origin = read(system, names('plant.boardwalkOrigin', 3));
  const position = read(system, names('plant.position', 22)).map((value, i) => i < 3 ? value - origin[i] : value);
  const velocity = read(system, names('plant.velocity', 21));
  const bodyPosition = read(system, names('bodyPosition', 15, 3)).map((value, i) => value - origin[i % 3]);
  const bodyRotation = read(system, names('bodyRotation', 15, 3, 3));
  const offset = read(system, ['jointPosition[10]'])[0] - position[16];
  const setJaw = bindInputs(system, ['action[10]']);
  const range = [-1, 1].map((action, tick) => {
    setJaw(Float64Array.of(action));
    system.advance_to((tick + 1) * tickSeconds);
    return read(system, ['commandedPosition[10]'])[0] - offset;
  });
  system.reset();
  const rig = readRuntimeRig(system, 'plant.');
  const jaw = calibratedJaw(rig, range, read(system, names('plant.gravity', 3)));
  const [substeps, useWarmStart, margin, friction] = read(system, ['plant.physicsStepsPerTick',
    'plant.useWarmStart', 'plant.margin', 'plant.frictionCoefficient']);
  return {origin, position, velocity, bodyPosition, bodyRotation, rig, jaw,
    substeps, useWarmStart: useWarmStart === 1, margin, friction};
}

function modelicaState(get, origin) {
  const view = get();
  return {
    position: Array.from(view.slice(0, 22), (value, i) => i < 3 ? value - origin[i] : value),
    velocity: Array.from(view.slice(22, 43)),
    acceleration: Array.from(view.slice(43, 64)),
    contacts: view[64],
  };
}

function stateOutputKeys(prefix) {
  return [...names(prefix + 'position', 22), ...names(prefix + 'velocity', 21),
    ...names(prefix + 'acceleration', 21), prefix + 'contactCount'];
}

// The policy interface is algebraic. Give both engines the same two signal-FMU
// communication steps so that each observation and servo target is read after
// its inputs have taken effect. The plant still advances four 5 ms substeps.
function walkingSignals(signals) {
  let setState, setAction, getObservation, getTarget;
  return {
    reset() {
      signals.reset();
      setState = bindInputs(signals, [...names('position', 22), ...names('velocity', 21), ...commandInputs]);
      setAction = bindInputs(signals, names('policyAction', 14));
      getObservation = bindOutputs(signals, names('policyObservation', 61));
      getTarget = bindOutputs(signals, positionOutputs);
    },
    observe(state, controls, tick) {
      setState(Float64Array.of(...state.position, ...state.velocity, ...controls));
      signals.advance_to((tick + 0.5) * tickSeconds);
      return getObservation();
    },
    command(action, tick) {
      setAction(action);
      signals.advance_to((tick + 1) * tickSeconds);
      return getTarget();
    },
  };
}

function modelicaEngine(system, calibration) {
  let setInputs, setAction, getState, getSolver, getTarget;
  return {
    reset() {
      system.reset();
      setInputs = bindInputs(system, commandInputs);
      setAction = bindInputs(system, [...names('policyAction', 14), 'action[10]']);
      getState = bindOutputs(system, stateOutputKeys('plant.'));
      getTarget = bindOutputs(system, positionOutputs);
      getSolver = bindOutputs(system, [...names('plant.soleForce', 2), 'plant.solverConverged']);
    },
    actuate(controls, action, jawAction) {
      setInputs(controls);
      setAction(Float64Array.of(...action, jawAction));
    },
    setEnvironment() { bindInputs(system, dryInputs)(dryValues); },
    verifyTarget(expected) {
      assert.deepEqual(getTarget(), expected, 'Applied Modelica controller target must match the shared policy interface');
    },
    step(tick) { system.advance_to((tick + 1) * tickSeconds); },
    state() { return modelicaState(getState, calibration.origin); },
    evidence() {
      const [left, right, converged] = getSolver();
      return {soleForceN: [left, right], converged: converged === 1};
    },
  };
}

function copyMuJoCo(data) {
  return {position: Array.from(data.qpos), velocity: Array.from(data.qvel),
    acceleration: Array.from(data.qacc), contacts: data.ncon};
}

function enumValue(value) { return typeof value === 'number' ? value : value.value; }

function mujocoEvidence(mj, model, data, contactForce) {
  const soleForceN = [0, 0];
  const surfaceDims = new Set();
  const deckLaw = new Map();
  let activeContacts = 0;
  for (let i = 0; i < data.ncon; i++) {
    const point = data.contact.get(i);
    if (point.efc_address < 0) continue;
    activeContacts++;
    const a = model.geom_bodyid[point.geom1], b = model.geom_bodyid[point.geom2];
    if (!a || !b) {
      surfaceDims.add(point.dim);
      const law = {dimension: point.dim, friction: Array.from(point.friction),
        solref: Array.from(point.solref), solimp: Array.from(point.solimp)};
      deckLaw.set(JSON.stringify(law), law);
    }
    const foot = a || b;
    if (a && b || foot !== 6 && foot !== 16) continue;
    mj.mj_contactForce(model, data, i, contactForce);
    const forces = contactForce.GetView();
    const frame = Array.from(point.frame);
    const vertical = forces[0] * frame[2] + forces[1] * frame[5] + forces[2] * frame[8];
    soleForceN[foot === 6 ? 0 : 1] += a ? -vertical : vertical;
  }
  const rowType = data.efc_type.slice(0, data.nefc);
  const friction = enumValue(mj.mjtConstraint.mjCNSTR_FRICTION_DOF);
  const limit = enumValue(mj.mjtConstraint.mjCNSTR_LIMIT_JOINT);
  const limitedJoints = [];
  rowType.forEach((type, row) => {
    if (type === limit) limitedJoints.push(mj.mj_id2name(model, enumValue(mj.mjtObj.mjOBJ_JOINT), data.efc_id[row]));
  });
  return {activeContacts, soleForceN, surfaceDims: Array.from(surfaceDims),
    deckLaw: Array.from(deckLaw.values()), limitedJoints,
    jointFrictionRows: rowType.filter(type => type === friction).length,
    jointLimitRows: limitedJoints.length,
    iterations: Array.from(data.solver_niter.slice(0, data.nisland))};
}

function applyMotorTargets(data, calibration, target, jawAction) {
  data.ctrl.set(target);
  data.ctrl[9] = calibration.jaw.range[jawAction > 0 ? 1 : 0];
}

function mujocoEngine(mj, model, data, calibration, contactForce) {
  return {
    reset() {
      mj.mj_resetData(model, data);
      data.qpos.set(calibration.position);
      data.qvel.set(calibration.velocity);
      mj.mj_forward(model, data);
    },
    actuate(controls, action, jawAction, target) {
      applyMotorTargets(data, calibration, target.subarray(0, 15), jawAction);
    },
    step() { for (let step = 0; step < substeps; step++) mj.mj_step(model, data); },
    state() { return copyMuJoCo(data); },
    evidence() { return mujocoEvidence(mj, model, data, contactForce); },
  };
}

async function runClosedLoop(engine, signals, policy, config, observeSolver = false) {
  engine.reset();
  signals.reset();
  let state = engine.state();
  engine.setEnvironment?.();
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
    const controls = Float64Array.of(...previousAction, forward, 0, 0, ...previousCommand,
      ...previousPosition, Number(tick > 0));
    const observation = signals.observe(state, controls, tick);
    const observed = performance.now();
    if (tick === 0) initialObservation = Array.from(observation);
    previousAction = await policy.run(observation);
    const inferred = performance.now();
    const target = signals.command(previousAction, tick);
    engine.actuate(controls, previousAction, jawAction, target);
    previousPosition = target.slice(0, 15);
    previousCommand = target.slice(15, 18);
    const commanded = performance.now();
    engine.step(tick);
    const stepped = performance.now();
    state = engine.state();
    const readback = performance.now();
    if (tick >= config.warmup) {
      totals.observationMs += observed - start;
      totals.inferenceMs += inferred - observed;
      totals.commandMs += commanded - inferred;
      totals.physicsMs += stepped - commanded;
      totals.readbackMs += readback - stepped;
    }
    assert([state.position, state.velocity, state.acceleration].every(values => values.every(Number.isFinite)), 'Non-finite state at tick ' + tick);
    if (observeSolver) {
      engine.verifyTarget?.(target);
      state.solver = engine.evidence();
    }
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
    maxLinearAcceleration: maximumDifference(a.acceleration.slice(0, 3), b.acceleration.slice(0, 3)),
    maxAngularAcceleration: maximumDifference(a.acceleration.slice(3, 6), b.acceleration.slice(3, 6)),
    maxHingeAcceleration: maximumDifference(a.acceleration.slice(6), b.acceleration.slice(6)),
    maxSoleForceN: maximumDifference(a.solver.soleForceN, b.solver.soleForceN),
    contacts: [a.contacts, b.solver.activeContacts],
  };
}

function firstIndex(values, pred) {
  const index = values.findIndex(pred);
  return index < 0 ? null : index + 1;
}

function compareTrace(rumoca, mujoco) {
  const delta = rumoca.map((state, i) => compareState(state, mujoco[i]));
  const peak = key => Math.max(...delta.map(row => row[key]));
  const firstContactMismatchTick = firstIndex(delta, row => row.contacts[0] !== row.contacts[1]);
  return {
    final: delta.at(-1), maxTrunkMeters: peak('trunkMeters'), maxTrunkRotationRad: peak('trunkRotationRad'),
    maxHingeRad: peak('maxHingeRad'), maxSoleForceN: peak('maxSoleForceN'),
    maxJawRad: peak('jawRad'),
    firstContactMismatchTick,
    beforeContactMismatch: firstContactMismatchTick > 1 ? delta[firstContactMismatchTick - 2] : null,
    atContactMismatch: firstContactMismatchTick === null ? null : delta[firstContactMismatchTick - 1],
    rumocaFallTick: firstIndex(rumoca, row => row.position[2] < pelvisFallHeight),
    mujocoFallTick: firstIndex(mujoco, row => row.position[2] < pelvisFallHeight),
    rumocaSolverFailureTick: firstIndex(rumoca, row => !row.solver.converged),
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

async function compareFromSameState(openFmi, config, hulls, calibration, settings, mj, model, data, contactForce, seed, command, tick, steps) {
  const initial = {
    ...Object.fromEntries(Object.entries(hulls).map(([name, value]) => [name.slice(6), value])),
    ...Object.fromEntries(names('boardwalkOrigin', 3).map(key => [key, 0])),
    ...Object.fromEntries(names('initialPosition', 22).map((key, i) => [key, seed.position[i]])),
    ...Object.fromEntries(names('initialVelocity', 21).map((key, i) => [key, seed.velocity[i]])),
    ...Object.fromEntries(names('initialAcceleration', 21).map((key, i) => [key, seed.acceleration[i]])),
    useWarmStart: calibration.useWarmStart, margin: calibration.margin, frictionCoefficient: calibration.friction,
  };
  const effective = {};
  const single = await openFmi(config['single-step'], 'single-step', initial, '', effective);
  try {
    assert.deepEqual(effective, settings, 'The one-step and production FMUs must expose and use the same solver settings');
    assert.deepEqual(readRuntimeRig(single, ''), calibration.rig,
      'The one-step and production FMUs must use the same calibrated rig');
    assert.equal(read(single, ['physicsStepsPerTick'])[0], 1);
    bindInputs(single, dryInputs)(dryValues);
    bindInputs(single, [...names('policyPosition', 15), 'action[10]'])(
      Float64Array.of(...command.positions, command.jawAction));
    const getState = bindOutputs(single, stateOutputKeys(''));
    const entry = modelicaState(getState, [0, 0, 0]);
    assert.deepEqual(entry.position, seed.position);
    assert.deepEqual(entry.velocity, seed.velocity);
    const getSolver = bindOutputs(single, ['solverConverged', ...names('soleForce', 2)]);
    mj.mj_resetData(model, data);
    data.qpos.set(seed.position);
    data.qvel.set(seed.velocity);
    applyMotorTargets(data, calibration, command.positions, command.jawAction);
    mj.mj_forward(model, data);
    data.qacc_warmstart.set(seed.acceleration);
    const samples = [];
    for (let step = 1; step <= steps; step++) {
      single.advance_to(step * stepSeconds);
      mj.mj_step(model, data);
      const next = modelicaState(getState, [0, 0, 0]);
      const [converged, left, right] = getSolver();
      next.solverConverged = converged === 1;
      next.solver = {soleForceN: [left, right]};
      const reference = copyMuJoCo(data);
      reference.solver = mujocoEvidence(mj, model, data, contactForce);
      samples.push({rumoca: next, mujoco: reference, delta: compareState(next, reference)});
    }
    assert.notDeepEqual(samples[0].rumoca.position, entry.position,
      'Export the standalone plant with a structural one-substep clock');
    const subsequentSteps = samples.slice(1).map(({delta, rumoca}) => ({delta, converged: rumoca.solverConverged}));
    return {tick, ...samples[0], subsequentSteps};
  } finally { single.free(); }
}

function nativeSummary(mj, model, rows) {
  const options = model.opt;
  const keys = ['timestep', 'iterations', 'ls_iterations', 'tolerance', 'ls_tolerance',
    'solver', 'jacobian', 'cone', 'integrator'];
  return {
    version: mj.mj_versionString(),
    options: Object.fromEntries(keys.map(key => [key, enumValue(options[key])])),
    warmStart: (options.disableflags & enumValue(mj.mjtDisableBit.mjDSBL_WARMSTART)) === 0,
    resolvedDeckContactDimensions: Array.from(new Set(rows.flatMap(row => row.solver.surfaceDims))).sort(),
    resolvedDeckParameters: Array.from(new Map(rows.flatMap(row => row.solver.deckLaw)
      .map(law => [JSON.stringify(law), law])).values()),
    activatedJointLimits: Array.from(new Set(rows.flatMap(row => row.solver.limitedJoints))).sort(),
    firstJointFrictionRowTick: firstIndex(rows, row => row.solver.jointFrictionRows > 0),
    firstJointLimitRowTick: firstIndex(rows, row => row.solver.jointLimitRows > 0),
    maxJointFrictionRows: Math.max(...rows.map(row => row.solver.jointFrictionRows)),
    maxJointLimitRows: Math.max(...rows.map(row => row.solver.jointLimitRows)),
    maxSolverIterations: Math.max(0, ...rows.flatMap(row => row.solver.iterations)),
  };
}

function walkCoverage(position, ticks, warm) {
  return {ticks, ...Object.fromEntries(Object.entries(warm).map(([engine, walk]) => [engine, {
    forwardMeters: walk.rows.at(-1).position[0] - position[0],
    contactTicks: walk.rows.filter(row => (row.solver.activeContacts ?? row.contacts) > 0).length,
  }]))};
}

async function countTiming(engines, signalsByEngine, policy, config, reference) {
  const [first, second] = Object.keys(engines);
  const samples = [];
  for (let pair = 0; pair < config.pairs; pair++) {
    const values = {};
    for (const engine of pair % 2 ? [second, first] : [first, second]) {
      const trial = await runClosedLoop(engines[engine], signalsByEngine[engine], policy, config);
      trial.rows.forEach((row, i) => {
        const {solver, ...expected} = reference[engine].rows[i];
        assert.deepEqual(row, expected, `Repeated ${engine} walk changed at tick ${i + 1}`);
      });
      values[engine] = trial.means;
    }
    samples.push(values);
  }
  return {node: process.version, tickSeconds, stepSeconds, policySha256, warmupTicks: config.warmup,
    measuredTicks: config.ticks - config.warmup, pairs: config.pairs, samples,
    [first]: medianTimes(samples.map(pair => pair[first])),
    [second]: medianTimes(samples.map(pair => pair[second])),
    pairedPhysicsRatio: median(samples.map(pair => pair[first].physicsMs / pair[second].physicsMs))};
}

async function compareSystemBuilds(config, openFmi, hulls, settings, calibration, systemEngine, signals, policy, reference) {
  const archive = config['compare-system'];
  const effective = {};
  const variant = await openFmi(archive, 'variant', hulls, 'plant.', effective);
  try {
    assert.deepEqual(effective, settings, 'Both builds must enable the same solver settings');
    assert.deepEqual(initialCalibration(variant), calibration, 'Both builds must initialize the same physical system');
    const engines = {system: systemEngine, variant: modelicaEngine(variant, calibration)};
    const walk = await runClosedLoop(engines.variant, signals, policy, config, true);
    assert.deepEqual(walk.rows, reference.rows, 'The variant must reproduce every state and solver output');
    assert.deepEqual(walk.commands, reference.commands, 'The variant must reproduce every command');
    const timing = await countTiming(engines, {system: signals, variant: signals}, policy, config, {system: reference, variant: walk});
    return {sha256: sha256(await readFile(archive)), timing};
  } finally {
    variant.free();
  }
}

async function compareWinningBuild(config, openFmi, hulls, settings, calibration, candidate, signals, policy, walk) {
  const effective = {};
  const plantArchive = config['baseline-system'];
  const signalsArchive = config['baseline-signals'];
  const plant = await openFmi(plantArchive, 'baseline-system', hulls, 'plant.', effective);
  let observer;
  try {
    assert.deepEqual(effective, settings, 'Historical replay must use the same solver settings');
    assert.deepEqual(initialCalibration(plant), calibration, 'Historical replay must use the same physical rig');
    observer = await openFmi(signalsArchive, 'baseline-signals');
    const engines = {candidate, baseline: modelicaEngine(plant, calibration)};
    const controllers = {candidate: signals, baseline: walkingSignals(observer)};
    const baseline = await runClosedLoop(engines.baseline, controllers.baseline, policy, config, true);
    const timing = await countTiming(engines, controllers, policy, config, {candidate: walk, baseline});
    return {systemSha256: sha256(await readFile(plantArchive)), signalsSha256: sha256(await readFile(signalsArchive)),
      ...verifyRetainedSpeed(timing.samples), timing};
  } finally {
    observer?.free();
    plant.free();
  }
}

async function main() {
  const config = configuration();
  await mkdir(config.output, {recursive: true});
  const {stage, open: openFmi} = await fmiLoader(config);
  const settings = {};
  const signals = await openFmi(config.signals, 'signals');
  // To pack hulls for the solid plant before initialization, read the exact
  // rig parameters from that plant's FMU. Verify their effective values once
  // initialization has the packed geometry.
  let hulls, system, calibration, jaw, fixtureRig;
  if (config['solid-planks']) {
    const {index} = await stage(config.system, 'system');
    fixtureRig = readRigStarts(index);
    jaw = calibratedJaw(fixtureRig, [0, 35 * Math.PI / 180], [0, 0, -9.80665]);
  } else {
    hulls = JSON.parse(await readFile(config.hulls, 'utf8'));
    assert(Object.keys(hulls).length && Object.keys(hulls).every(name => name.startsWith('plant.')),
      'Expected packed plant hull parameters');
    system = await openFmi(config.system, 'system', hulls, 'plant.', settings);
    calibration = initialCalibration(system);
    jaw = calibration.jaw;
  }
  const mjb = join(config.output, 'boardwalk.mjb');
  const fixture = await boardwalk.buildBoardwalkReference({
    glb: config.glb, robot: config['pollen-mjlab'], mujoco: config.mujoco, pinned: config.reference, output: mjb,
    jaw, deckOnly: config['deck-only'],
  });
  const {default: loadMuJoCo} = await import(pathToFileURL(join(config.mujoco, 'mujoco.js')));
  const mj = await loadMuJoCo();
  const vfs = new mj.MjVFS();
  vfs.addBuffer('boardwalk.mjb', await readFile(mjb));
  const model = mj.MjModel.from_binary_path('boardwalk.mjb', vfs);
  vfs.delete();
  if (config['solid-planks']) {
    const {packBoardwalkSolids} = await import('./pack-ocean-solid-planks.mjs');
    const packed = packBoardwalkSolids(mj, model);
    hulls = packed.parameters;
    fixture.solidGeometry = packed.dimensions;
    await writeFile(config.hulls, JSON.stringify(hulls));
    system = await openFmi(config.system, 'system', hulls, 'plant.', settings);
    calibration = initialCalibration(system);
    assert.deepEqual(calibration.rig, fixtureRig, 'The initialized plant must use the rig in the native fixture');
    const {range, ...geometry} = calibration.jaw;
    const {range: pinnedRange, ...expected} = jaw;
    assert.deepEqual(geometry, expected, 'The initialized plant and native fixture must agree on jaw and gravity');
    assert(maximumDifference(range, pinnedRange) < 1e-12, 'Expected the calibrated 35-degree Ocean jaw');
  }
  if (config.gate !== 'diagnostic') {
    assert(settings.useSolidPlankContacts && settings.useConstraintDryFriction && settings.useConstraintJointLimits,
      'Strict comparison requires finite solid contacts, joint friction rows and joint limits in both exports');
  }
  assert.equal(calibration.substeps, substeps, 'Compare the four-step production plant');
  assert.equal(model.opt.timestep, stepSeconds);
  assert.equal(enumValue(model.opt.integrator), enumValue(mj.mjtIntegrator.mjINT_EULER));
  assert.equal(enumValue(model.opt.solver), enumValue(mj.mjtSolver.mjSOL_NEWTON));
  if (!calibration.useWarmStart) model.opt.disableflags |= enumValue(mj.mjtDisableBit.mjDSBL_WARMSTART);
  const data = new mj.MjData(model);
  const contactForce = new mj.DoubleBuffer(6);
  const policy = await policyRunner(config);
  const engines = {rumoca: modelicaEngine(system, calibration),
    mujoco: mujocoEngine(mj, model, data, calibration, contactForce)};
  const commonSignals = walkingSignals(signals);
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
    for (const engine of ['rumoca', 'mujoco']) warm[engine] = await runClosedLoop(engines[engine], commonSignals, policy, config, true);
    assert.deepEqual(warm.rumoca.initialObservation, warm.mujoco.initialObservation);
    assert.deepEqual(warm.rumoca.commands[0], warm.mujoco.commands[0]);
    const closedLoop = compareTrace(warm.rumoca.rows, warm.mujoco.rows);
    engines.mujoco.reset();
    const sharedRows = warm.rumoca.commands.map(({positions, jawAction}) => {
      applyMotorTargets(data, calibration, positions, jawAction);
      engines.mujoco.step();
      return {...engines.mujoco.state(), solver: engines.mujoco.evidence()};
    });
    const sharedPositionTargets = compareTrace(warm.rumoca.rows, sharedRows);
    const probes = [];
    const seed = {position: calibration.position, velocity: calibration.velocity,
      acceleration: read(system, names('plant.initialAcceleration', 21))};
    const probeTicks = new Map([0, 1, 9, 79, 159, 239].map(tick => [tick, 1]));
    for (const trace of [closedLoop, sharedPositionTargets]) {
      const tick = trace.firstContactMismatchTick;
      if (tick !== null) probeTicks.set(tick - 1, substeps);
    }
    // Start from the same Rumoca state and command at the first differing
    // control tick to distinguish a local step difference from earlier drift.
    for (const [tick, steps] of [...probeTicks].sort(([a], [b]) => a - b)) {
      if (tick >= config.ticks) continue;
      probes.push(await compareFromSameState(openFmi, config, hulls, calibration, settings, mj, model, data, contactForce,
        tick === 0 ? seed : warm.rumoca.rows[tick - 1], warm.rumoca.commands[tick], tick, steps));
    }
    const coverage = walkCoverage(calibration.position, config.ticks, warm);
    const parity = verifyParity(initial, probes, closedLoop, sharedPositionTargets, coverage);
    const timing = config.gate === 'diagnostic' || config.gate === 'faster' && parity.status === 'passed'
      ? await countTiming(engines, {rumoca: commonSignals, mujoco: commonSignals}, policy, config, warm) : null;
    const speed = parity.status !== 'passed' || config.gate === 'faster'
      ? verifySpeed(parity, timing?.samples) : {status: 'unmeasured'};
    const report = {
      fixture, initial, firstStep: probes[0], probes, closedLoop, sharedPositionTargets, coverage,
      inputSha256: Object.fromEntries(await Promise.all([
        'system', 'single-step', 'signals', 'glb', 'reference', 'hulls',
      ].map(async key => [key, sha256(await readFile(config[key]))]))),
      solver: {rumoca: {substeps, stepSeconds, warmStart: calibration.useWarmStart,
        margin: calibration.margin, frictionCoefficient: calibration.friction, ...settings},
      mujoco: nativeSummary(mj, model, warm.mujoco.rows)},
      gate: config.gate, parity, speed, timing,
    };
    if (config['baseline-system']) {
      report.historicalSpeed = speed.status === 'passed'
        ? await compareWinningBuild(config, openFmi, hulls, settings, calibration, engines.rumoca, commonSignals, policy, warm.rumoca)
        : {status: 'blocked-by-speed-gate'};
      if (report.historicalSpeed.status !== 'passed') process.exitCode = 1;
    }
    if (config['compare-system']) {
      report.variantComparison = await compareSystemBuilds(config, openFmi, hulls, settings, calibration,
        engines.rumoca, commonSignals, policy, warm.rumoca);
    }
    await writeFile(join(config.output, 'report.json'), JSON.stringify(report, null, 2));
    console.log(JSON.stringify(report));
    if (config.gate !== 'diagnostic' && parity.status !== 'passed' ||
        config.gate === 'faster' && speed.status !== 'passed') process.exitCode = 1;
  } finally {
    await policy.free();
    contactForce.delete(); data.delete(); model.delete(); system.free(); signals.free();
  }
}

await main();
