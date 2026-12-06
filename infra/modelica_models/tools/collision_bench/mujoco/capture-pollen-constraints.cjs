// SPDX-License-Identifier: Apache-2.0
const { chromium } = require('playwright');
const { writeFile } = require('node:fs/promises');
const { strict: assert } = require('node:assert');

const reference = 'https://pollen-robotics-microduck-simulator.hf.space/';

async function collect() {
  function captureBodyParameters(model) {
    const root = model.body('trunk_base').id;
    const bodies = Array.from(model.body_rootid, (id, body) => id === root ? body : -1).filter(body => body >= 0);
    const slice = (values, item, width) => Array.from(values.subarray(item * width, (item + 1) * width));
    const hinges = bodies.slice(1).map(body => {
      const joint = model.body_jntadr[body];
      if (model.body_jntnum[body] !== 1 || model.jnt_type[joint] !== 3
        || slice(model.jnt_pos, joint, 3).some(value => value !== 0)) {
        throw new Error('Expected one hinge at each articulated body origin');
      }
      return joint;
    });
    return {
      parent: bodies.map(body => bodies.indexOf(model.body_parentid[body]) + 1),
      mountPosition: bodies.slice(1).flatMap(body => slice(model.body_pos, body, 3)),
      mountOrientation: bodies.slice(1).flatMap(body => slice(model.body_quat, body, 4)),
      axis: hinges.flatMap(joint => slice(model.jnt_axis, joint, 3)),
      referencePosition: hinges.map(joint => model.qpos0[model.jnt_qposadr[joint]]),
      armature: hinges.map(joint => model.dof_armature[model.jnt_dofadr[joint]]),
      mass: bodies.map(body => model.body_mass[body]),
      centerOfMass: bodies.flatMap(body => slice(model.body_ipos, body, 3)),
      principalAxes: bodies.flatMap(body => slice(model.body_iquat, body, 4)),
      principalInertia: bodies.flatMap(body => slice(model.body_inertia, body, 3)),
      gravity: Array.from(model.opt.gravity),
    };
  }

  const { data, model, mujoco, sessions, ort, lastAction, buildObs } = window.rl;
  const { nv, nq } = model;
  const freeJoints = Array.from(model.jnt_type, (kind, joint) =>
    kind === 0 ? [model.jnt_qposadr[joint], model.jnt_dofadr[joint]] : null).filter(Boolean);
  if (model.dof_dampingpoly.some(coefficient => coefficient !== 0)) {
    throw new Error('The articulated step probe expects linear joint damping');
  }
  const damping = Array.from(model.dof_damping);
  const bodyParameters = captureBodyParameters(model);
  const key = model.key('STAND');
  const home = Float32Array.from(key.ctrl).slice(0, 14);
  const denseMass = new mujoco.DoubleBuffer(nv * nv);
  const frames = [];
  try {
    for (const task of ['stand', 'walk', 'sit']) {
      mujoco.mj_resetDataKeyframe(model, data, key.id);
      lastAction.fill(0);
      mujoco.mj_forward(model, data);
      for (let tick = 0; tick < 140; tick++) {
        const obs = Float32Array.from(buildObs());
        obs.fill(0, 48);
        const sit = task === 'sit' && tick >= 30;
        obs[48] = task === 'walk' ? 0.25 : Number(sit && tick < 100);
        const policy = sit ? sessions.sitstand : sessions.walk;
        const features = new ort.Tensor('float32', obs, [1, 61]);
        const prediction = await policy.run({ [policy.inputNames[0]]: features });
        lastAction.set(prediction[policy.outputNames[0]].data);
        for (let joint = 0; joint < 14; joint++) data.ctrl[joint] = home[joint] + lastAction[joint];
        let frame;
        if (tick % 4 === 0) {
          mujoco.mj_forward(model, data);
          const n = data.nefc;
          const take = (array, size) => Array.from(array.subarray(0, size));
          mujoco.mj_fullM(model, data, denseMass);
          frame = { task, tick,
            mass: Array.from(denseMass.GetView()),
            jacobian: take(data.efc_J, n * nv),
            regularization: take(data.efc_R, n),
            reference: take(data.efc_aref, n),
            frictionLimit: take(data.efc_frictionloss, n),
            rowKind: take(data.efc_type, n),
            free: take(data.qacc_smooth, nv),
            acceleration: take(data.qacc, nv),
            force: take(data.efc_force, n),
            position: take(data.qpos, nq),
            velocity: take(data.qvel, nv),
            bias: take(data.qfrc_bias, nv),
          };
        }
        for (let substep = 0; substep < 4; substep++) {
          mujoco.mj_step(model, data);
          if (substep === 0 && frame) {
            frame.positionNext = Array.from(data.qpos);
            frame.velocityNext = Array.from(data.qvel);
            frames.push(frame);
          }
        }
      }
    }
  } finally {
    denseMass.delete();
  }
  return { mujocoVersion: mujoco.mj_versionString(), timestep: model.opt.timestep, nq, nv, freeJoints, damping, bodyParameters, frames };
}

async function main() {
  const destination = process.argv[2];
  assert(destination, 'Usage: node capture-pollen-constraints.cjs OUTPUT.json');
  const browser = await chromium.launch({ executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE });
  try {
    const page = await browser.newPage();
    await page.addInitScript(() => {
      const schedule = window.requestAnimationFrame.bind(window);
      window.requestAnimationFrame = callback => schedule(now => {
        if (!window.freezePollen) callback(now);
      });
      const serialize = XMLSerializer.prototype.serializeToString;
      XMLSerializer.prototype.serializeToString = function (doc) {
        const option = doc.querySelector('mujoco > option');
        if (option && doc.querySelector('key[name="STAND"]')) {
          for (const [key, val] of Object.entries({ jacobian: 'dense', tolerance: '1e-13', solver: 'Newton', integrator: 'Euler' })) {
            option.setAttribute(key, val);
          }
          const flags = doc.createElement('flag');
          flags.setAttribute('warmstart', 'disable');
          option.appendChild(flags);
        }
        return serialize.call(this, doc);
      };
    });
    await page.goto(reference, { waitUntil: 'domcontentloaded' });
    await page.waitForFunction(() => window.rl?.sessions?.sitstand && window.rl?.model, null, { timeout: 60000 });
    await page.evaluate(() => { window.freezePollen = true; });
    await page.waitForFunction(async () => {
      const before = window.rl.data.time;
      await new Promise(resolve => setTimeout(resolve, 100));
      return window.rl.data.time === before;
    });
    const capture = await page.evaluate(collect);
    assert.equal(capture.frames.length, 105);
    assert.deepEqual(capture.freeJoints, [[0, 0], [21, 20]], 'Unexpected MuJoCo joint layout');
    const rows = new Set(capture.frames.flatMap(frame => frame.rowKind));
    const maxRows = Math.max(...capture.frames.map(frame => frame.rowKind.length));
    console.log(JSON.stringify({ mujocoVersion: capture.mujocoVersion, timestep: capture.timestep,
      nv: capture.nv, rows: [...rows], maxRows, frames: capture.frames.length }));
    await writeFile(destination, JSON.stringify(capture));
  } finally {
    await browser.close();
  }
}

main().catch(error => { console.error(error); process.exitCode = 1; });
