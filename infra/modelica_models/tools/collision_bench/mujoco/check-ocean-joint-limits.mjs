// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';

const [archive, microduckWeb, jco, mujoco, boardwalk] = process.argv.slice(2);
assert(boardwalk, 'Usage: node check-ocean-joint-limits.mjs PROBE.fmu MICRODUCK_WEB JCO_MODULE MUJOCO_DIR BOARDWALK.mjb');
const {buildFmu, writeBuildFiles} = await import(pathToFileURL(resolve(microduckWeb, 'scripts/build-fmu.mjs')));
const {openFmuSession} = await import(pathToFileURL(resolve(microduckWeb, 'site/fmu-session.js')));
const {default: loadMuJoCo} = await import(pathToFileURL(resolve(mujoco, 'mujoco.js')));
const mj = await loadMuJoCo();
const vfs = new mj.MjVFS();
vfs.addBuffer('boardwalk.mjb', await readFile(boardwalk));
const model = mj.MjModel.from_binary_path('boardwalk.mjb', vfs);
const staging = await mkdtemp(join(tmpdir(), 'rumoca-hinge-stop-'));
const names = (label, count) => Array.from({length: count}, (_, i) => label + '[' + (i + 1) + ']');
const parameters = (label, values) => Object.fromEntries(names(label, values.length).map((k, i) => [k, values[i]]));

function checkReferenceWeights(plant, hipWidth) {
  // The floating joint and each hinge identify the calibrated robot bodies in order.
  const bodies = Array.from(model.jnt_bodyid);
  for (const [output, expected] of [
    ['linearWeight', bodies.map(i => model.body_invweight0[2 * i])],
    ['angularWeight', bodies.map(i => model.body_invweight0[2 * i + 1])],
    ['coordinateWeight', model.dof_invweight0],
  ]) {
    const actual = plant.read_bound(plant.bind_outputs(JSON.stringify(names(output, expected.length))));
    const maxRelativeError = Math.max(...expected.map((v, i) => Math.abs(actual[i] - v) / v));
    const result = {hipWidth, output, maxRelativeError};
    assert(maxRelativeError < 1e-8, JSON.stringify(result));
    console.log(JSON.stringify(result));
  }
}

try {
  const {index, files} = await buildFmu(await readFile(archive), {jco: resolve(jco)});
  await writeBuildFiles(staging, files);
  const session = overrides => openFmuSession({
    index, parameters: overrides, base: pathToFileURL(staging + '/'),
    fetch: async url => new Response(await readFile(new URL(url))),
  });
  const initial = await session({});
  let q0;
  try {
    q0 = initial.read_bound(initial.bind_outputs(JSON.stringify(names('position', model.nq))));
    checkReferenceWeights(initial, 0.035);
  } finally {
    initial.free();
  }
  // Keep the body airborne and use the same local coordinates for both plants.
  q0.set([0, 0, 1]);
  for (const stops of [[[1, 0]], [[1, 1]], [[10, 1]], [[15, 0]], [[1, 1], [15, 0]]]) {
    const data = new mj.MjData(model);
    let plant;
    try {
      data.qpos.set(q0);
      data.ctrl.set(q0.subarray(7));
      for (const [joint, side] of stops) {
        const sign = side ? 1 : -1;
        data.qpos[model.jnt_qposadr[joint]] = model.jnt_range[2 * joint + side] + 0.008 * sign;
        data.qvel[model.jnt_dofadr[joint]] = 0.25 * sign;
      }
      plant = await session({...parameters('boardwalkOrigin', [0, 0, 0]),
        ...parameters('initialPosition', data.qpos), ...parameters('initialVelocity', data.qvel)});
      const input = plant.bind_inputs(JSON.stringify([...names('policyPosition', model.nu), 'action[10]']));
      plant.write_bound(input, Float64Array.of(...data.ctrl, -1));
      const output = plant.bind_outputs(JSON.stringify([...names('velocity', model.nv), 'contactCount', 'solverConverged']));
      mj.mj_step(model, data);
      plant.advance_to(model.opt.timestep);
      const actual = plant.read_bound(output);
      assert.equal(actual[model.nv], 0);
      assert.equal(actual[model.nv + 1], 1);
      assert.equal(data.ncon, 0);
      const types = data.efc_type.subarray(0, data.nefc);
      assert.equal(types.filter(x => x === mj.mjtConstraint.mjCNSTR_LIMIT_JOINT.value).length, stops.length);
      const maxVelocityError = Math.max(...data.qvel.map((v, i) => Math.abs(v - actual[i])));
      assert(maxVelocityError < 2e-7, JSON.stringify({stops, maxVelocityError}));
      console.log(JSON.stringify({stops, maxVelocityError}));
    } finally {
      plant?.free();
      data.delete();
    }
  }
  const hipWidth = 0.045;
  const wider = await session({hipWidth});
  const data = new mj.MjData(model);
  try {
    for (const [hip, sign] of [['left_hip_yaw', 1], ['right_hip_yaw', -1]]) {
      const joint = mj.mj_name2id(model, mj.mjtObj.mjOBJ_JOINT.value, hip);
      assert(joint >= 0);
      model.body_pos[3 * model.jnt_bodyid[joint] + 1] = sign * hipWidth / 2;
    }
    mj.mj_setConst(model, data);
    checkReferenceWeights(wider, hipWidth);
  } finally {
    data.delete();
    wider.free();
  }
} finally {
  model.delete();
  vfs.delete();
  await rm(staging, {recursive: true, force: true});
}
