// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import { mkdtemp, readFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';

const args = process.argv.slice(2);
const benchmark = args.at(-1) === '--time';
if (benchmark) args.pop();
const [archive, mujocoDirectory, microduckWeb, jcoModule, coupledArchive] = args;
assert(jcoModule, 'Usage: node compare-integration.mjs PROBE.fmu MUJOCO_PACKAGE MICRODUCK_WEB JCO_MODULE [COUPLED.fmu]');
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

async function openProbe(file, destination) {
  const { indexFile, indexSha256, files } = await buildFmu(await readFile(file), { jco: resolve(jcoModule) });
  await writeBuildFiles(destination, files);
  const base = pathToFileURL(join(destination, indexFile));
  const fetch = async url => new Response(await readFile(new URL(url)));
  const index = await loadFmuIndex(base, indexSha256, { fetch });
  return openFmuSession({ index, base, fetch });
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
    const indexed = (name, count) => Array.from({ length: count }, (_, i) => `${name}[${i + 1}]`);
    const rowCount = 10;
    const dofs = 2;
    const rows = Array.from({ length: rowCount }, (_, i) => [`jacobian[${i + 1},1]`, `jacobian[${i + 1},2]`]).flat();
    const inputs = component.bind_inputs(JSON.stringify([
      'mass[1,1]', 'mass[1,2]', 'mass[2,1]', 'mass[2,2]', ...rows,
      ...indexed('regularization', rowCount), ...indexed('reference', rowCount),
      ...indexed('free', dofs), ...indexed('frictionLimit', rowCount),
    ]));
    const outputs = component.bind_outputs(JSON.stringify([
      ...indexed('acceleration', dofs), ...indexed('force', rowCount), 'converged',
    ]));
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
    const jacobianOffset = dofs * dofs;
    const regularizationOffset = jacobianOffset + rowCount * dofs;
    const referenceOffset = regularizationOffset + rowCount;
    const freeOffset = referenceOffset + rowCount;
    const frictionOffset = freeOffset + dofs;
    for (const { height, normal, lateral } of cases) {
      mu.mj_resetData(contactModel, contactState);
      contactState.qpos[0] = height;
      contactState.qvel.set([normal, lateral]);
      mu.mj_forward(contactModel, contactState);
      const n = contactState.nefc;
      assert(n === dofs || n === rowCount, `Expected only dry friction and contact rows, found ${n}`);
      // The contact geometry and constraint coefficients come from the same
      // MuJoCo state. This comparison isolates the numerical contact solve.
      const packet = new Float64Array(frictionOffset + rowCount);
      mu.mj_fullM(contactModel, contactState, mass);
      packet.set(mass.GetView());
      packet.fill(1, regularizationOffset, referenceOffset);
      packet.set(contactState.efc_J.subarray(0, n * dofs), jacobianOffset);
      packet.set(contactState.efc_R.subarray(0, n), regularizationOffset);
      packet.set(contactState.efc_aref.subarray(0, n), referenceOffset);
      packet.set(contactState.qacc_smooth, freeOffset);
      packet.set(contactState.efc_frictionloss.subarray(0, n), frictionOffset);
      component.write_bound(inputs, packet);
      const result = component.read_bound(outputs);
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
