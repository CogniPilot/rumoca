// SPDX-License-Identifier: Apache-2.0
const { chromium } = require('playwright');
const { createHash } = require('node:crypto');
const { writeFile } = require('node:fs/promises');
const { strict: assert } = require('node:assert');

const hostedReference = 'https://pollen-robotics-microduck-simulator.hf.space/';

async function collect({feedback}) {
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

  function captureContactPoints(model, data) {
    const active = [];
    for (let i = 0; i < data.ncon; i++) {
      const point = data.contact.get(i);
      if (point.efc_address < 0) continue;
      active.push({
        geomA: point.geom1,
        geomB: point.geom2,
        bodyA: model.geom_bodyid[point.geom1] + 1,
        bodyB: model.geom_bodyid[point.geom2] + 1,
        dimension: point.dim,
        address: point.efc_address,
        position: Array.from(point.pos),
        frame: Array.from(point.frame),
        friction: Array.from(point.friction),
        distance: point.dist,
        margin: point.includemargin,
        solref: Array.from(point.solref),
        solimp: Array.from(point.solimp),
      });
    }
    return active;
  }

  function captureFloor(model) {
    const floor = Array.from(model.geom_type).findIndex((type, geom) => type === 0 && model.geom_bodyid[geom] === 0);
    if (floor < 0) throw new Error('Expected one static arena plane');
    const pair = new Set();
    for (let i = 0; i < model.npair; i++) {
      const a = model.pair_geom1[i], b = model.pair_geom2[i];
      if (a === floor || b === floor) pair.add(a === floor ? b : a);
    }
    const meshes = [];
    for (let geom = 0; geom < model.ngeom; geom++) {
      if (model.geom_type[geom] !== 7) continue;
      if (!pair.has(geom) && !(model.geom_contype[geom] & model.geom_conaffinity[floor])
          && !(model.geom_contype[floor] & model.geom_conaffinity[geom])) continue;
      const mesh = model.geom_dataid[geom], start = model.mesh_vertadr[mesh], count = model.mesh_vertnum[mesh];
      const graph = model.mesh_graphadr[mesh];
      const hull = [];
      if (graph >= 0) {
        const size = model.mesh_graph[graph], offset = graph + 2 + 2 * size;
        for (let i = 0; i < size; i++) {
          const vertex = model.mesh_graph[graph + 2 + size + i], neighbors = [];
          for (let edge = offset + model.mesh_graph[graph + 2 + i]; model.mesh_graph[edge] >= 0; edge++) {
            neighbors.push(model.mesh_graph[edge] + 1);
          }
          hull.push({ vertex: vertex + 1, neighbors });
        }
      }
      meshes.push({ geom, radius: model.geom_rbound[geom], body: model.geom_bodyid[geom] + 1,
        mountPosition: Array.from(model.geom_pos.subarray(3 * geom, 3 * geom + 3)),
        mountOrientation: Array.from(model.geom_quat.subarray(4 * geom, 4 * geom + 4)),
        vertices: Array.from(model.mesh_vert.subarray(3 * start, 3 * (start + count))), hull });
    }
    return { floor, meshes };
  }

  function captureActuators(model) {
    return Array.from({ length: model.nu }, (_, actuator) => {
      const joint = model.actuator_trnid[2 * actuator];
      const dof = model.jnt_dofadr[joint];
      const controlRange = Array.from(model.actuator_ctrlrange.subarray(2 * actuator, 2 * actuator + 2));
      const forceRange = Array.from(model.actuator_forcerange.subarray(2 * actuator, 2 * actuator + 2));
      // Joint transmission, fixed gain, affine bias and no activation dynamics.
      if (model.actuator_trntype[actuator] !== 0 || model.actuator_dyntype[actuator] !== 0 ||
          model.actuator_gaintype[actuator] !== 0 || model.actuator_biastype[actuator] !== 1 ||
          !(controlRange[0] < controlRange[1]) || !(forceRange[0] < forceRange[1]) || dof < 6 || dof >= 20) {
        throw new Error('Expected a limited hinge position servo with affine bias');
      }
      return {
        dof: dof + 1,
        gear: model.actuator_gear[6 * actuator],
        gain: model.actuator_gainprm[10 * actuator],
        bias: Array.from(model.actuator_biasprm.subarray(10 * actuator, 10 * actuator + 3)),
        controlRange,
        forceRange,
      };
    });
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
  const servo = captureActuators(model);
  const groundGeometry = captureFloor(model);
  const ball = model.body_jntadr[model.nbody - 1];
  const ballBody = model.jnt_bodyid[ball];
  if (model.jnt_type[ball] !== 0 || model.jnt_qposadr[ball] !== 21 || model.jnt_dofadr[ball] !== 20 ||
      model.body_ipos.subarray(3 * ballBody, 3 * ballBody + 3).some(value => value !== 0)) {
    throw new Error('Expected the arena ball to have a centered floating joint');
  }
  const arenaBall = {
    mass: model.body_mass[ballBody],
    inertia: Array.from(model.body_inertia.subarray(3 * ballBody, 3 * ballBody + 3)),
    principalAxes: Array.from(model.body_iquat.subarray(4 * ballBody, 4 * ballBody + 4)),
  };
  const contactTopology = {
    parent: Array.from(model.body_parentid, (parent, body) => body === 0 ? 0 : parent + 1),
    firstDof: Array.from(model.body_dofadr, address => address + 1),
    dofCount: Array.from(model.body_dofnum),
    joint: Array.from(model.body_jntadr, address => address + 1),
    inverseWeight: Array.from(model.body_invweight0),
    frictionImpedanceRatio: model.opt.impratio,
    dryFriction: Array.from(model.dof_frictionloss),
    jointWeight: Array.from(model.dof_invweight0),
    jointSolverReference: Array.from(model.dof_solref),
    jointSolverImpedance: Array.from(model.dof_solimp),
  };
  const key = model.key('STAND');
  const home = Float32Array.from(key.ctrl).slice(0, 14);
  const gyro = model.sensor('imu_ang_vel');
  const gyroSite = model.sensor_objid[gyro.id];
  const gyroMount = Array.from(model.site_quat.subarray(4 * gyroSite, 4 * gyroSite + 4));
  if (feedback && model.site_bodyid[gyroSite] !== model.body('trunk_base').id) {
    throw new Error('The Pollen policy gyro must be mounted on the trunk');
  }
  const denseMass = new mujoco.DoubleBuffer(nv * nv);
  const frames = [];
  const trajectories = [];
  try {
    for (const task of ['stand', 'walk', 'sit']) {
      const controls = [];
      const policyInputs = [];
      const policyActions = [];
      mujoco.mj_resetDataKeyframe(model, data, key.id);
      lastAction.fill(0);
      mujoco.mj_forward(model, data);
      for (let tick = 0; tick < 140; tick++) {
        // Synchronize the gyro and the pose at the same control boundary.
        if (feedback) mujoco.mj_forward(model, data);
        const obs = Float32Array.from(buildObs());
        if (!feedback) obs.fill(0, 48);
        const sit = task === 'sit' && tick >= 30;
        obs[48] = task === 'walk' ? 0.25 : Number(sit && tick < 100);
        const policy = sit ? sessions.sitstand : sessions.walk;
        const features = new ort.Tensor('float32', obs, [1, 61]);
        const prediction = await policy.run({ [policy.inputNames[0]]: features });
        lastAction.set(prediction[policy.outputNames[0]].data);
        if (feedback) {
          policyInputs.push(Array.from(obs));
          policyActions.push(Array.from(lastAction));
        }
        for (let joint = 0; joint < 14; joint++) data.ctrl[joint] = home[joint] + lastAction[joint];
        controls.push(Array.from(data.ctrl));
        let frame;
        if (tick % 4 === 0) {
          mujoco.mj_forward(model, data);
          const n = data.nefc;
          const take = (array, size) => Array.from(array.subarray(0, size));
          if (data.xfrc_applied.some(value => value !== 0)) {
            throw new Error('The replay requires zero external body wrenches');
          }
          mujoco.mj_fullM(model, data, denseMass);
          frame = { task, tick,
            mass: Array.from(denseMass.GetView()),
            jacobian: take(data.efc_J, n * nv),
            regularization: take(data.efc_R, n),
            reference: take(data.efc_aref, n),
            frictionLimit: take(data.efc_frictionloss, n),
            rowKind: take(data.efc_type, n),
            free: take(data.qacc_smooth, nv),
            warmAcceleration: take(data.qacc_warmstart, nv),
            acceleration: take(data.qacc, nv),
            force: take(data.efc_force, n),
            position: take(data.qpos, nq),
            velocity: take(data.qvel, nv),
            bias: take(data.qfrc_bias, nv),
            control: take(data.ctrl, model.nu),
            actuatorEffort: take(data.qfrc_actuator, nv),
            nonServoEffort: Array.from({ length: nv }, (_, i) =>
              data.qfrc_applied[i] + data.qfrc_passive[i] - data.qfrc_damper[i]),
            contacts: captureContactPoints(model, data),
            groundGeometries: [groundGeometry.floor, ...groundGeometry.meshes.map(mesh => mesh.geom)]
              .map(geom => [...data.geom_xpos.subarray(3 * geom, 3 * geom + 3),
                ...data.geom_xmat.subarray(9 * geom, 9 * geom + 9)]),
            bodyPosition: take(data.xpos, 3 * model.nbody),
            bodyRotation: take(data.xmat, 9 * model.nbody),
            jointAnchor: take(data.xanchor, 3 * model.njnt),
            jointAxis: take(data.xaxis, 3 * model.njnt),
            rowCoefficients: take(data.efc_KBIP, 4 * n),
            rowVelocity: take(data.efc_vel, n),
            diagonalApproximation: take(data.efc_diagA, n),
          };
        }
        for (let substep = 0; substep < 4; substep++) {
          mujoco.mj_step(model, data);
          if (substep === 0 && frame) {
            frame.positionNext = Array.from(data.qpos);
            frame.velocityNext = Array.from(data.qvel);
          }
        }
        if (frame) {
          frame.intervalPositionNext = Array.from(data.qpos);
          frame.intervalVelocityNext = Array.from(data.qvel);
          frames.push(frame);
        }
      }
      trajectories.push({task, controls, position: Array.from(data.qpos), velocity: Array.from(data.qvel),
        ...(feedback ? {policyInputs, policyActions} : {})});
    }
  } finally {
    denseMass.delete();
  }
  return { mujocoVersion: mujoco.mj_versionString(), timestep: model.opt.timestep, nq, nv, freeJoints, damping,
    bodyParameters, contactTopology, servo, arenaBall, groundGeometry, frames, trajectories,
    ...(feedback ? {policy: {home: Array.from(home), gyroMount}} : {}) };
}

async function main() {
  const destination = process.argv[2];
  const feedback = process.argv.includes('--feedback');
  const modelBinary = process.argv.find(argument => argument.startsWith('--model-binary='))?.slice(15);
  const reference = process.argv.find(argument => argument.startsWith('--reference='))?.slice(12) ?? hostedReference;
  const slope = process.argv.find(argument => argument.startsWith('--slope='))?.slice(8);
  const angles = slope?.split(',').map(Number) ?? [0,0];
  assert(destination, 'Usage: node capture-pollen-constraints.cjs OUTPUT.json [--feedback] [--slope=PITCH,ROLL] [--model-binary=PATH] [--reference=URL]');
  assert(angles.length === 2 && angles.every(value => Number.isFinite(value) && Math.abs(value) < 45),
    'Expected two slope angles in degrees, each below 45 degrees in magnitude');
  const browser = await chromium.launch({ executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE });
  try {
    const page = await browser.newPage();
    const policyFiles = new Map();
    if (feedback) page.on('response', response => {
      const file = new URL(response.url()).pathname.split('/').at(-1);
      if (response.ok() && file.endsWith('.onnx') && !policyFiles.has(file)) {
        policyFiles.set(file, response.body().then(bytes => createHash('sha256').update(bytes).digest('hex')));
      }
    });
    await page.addInitScript(({angles:[pitch,roll],paired}) => {
      const schedule = window.requestAnimationFrame.bind(window);
      window.requestAnimationFrame = callback => schedule(now => {
        if (!window.freezePollen) callback(now);
      });
      const serialize = XMLSerializer.prototype.serializeToString;
      XMLSerializer.prototype.serializeToString = function (doc) {
        const option = doc.querySelector('mujoco > option');
        const key = doc.querySelector('key[name="STAND"]');
        if (option && key) {
          for (const [key, val] of Object.entries({ jacobian: 'dense', tolerance: '1e-13', solver: 'Newton', integrator: 'Euler' })) {
            option.setAttribute(key, val);
          }
          if (paired) {
            option.setAttribute('cone','pyramidal');
            option.setAttribute('iterations','24');
            option.setAttribute('ls_iterations','56');
            option.setAttribute('ls_tolerance','1e-13');
          }
          const flags = doc.createElement('flag');
          flags.setAttribute('warmstart', 'disable');
          option.appendChild(flags);
          if (pitch || roll) {
            const sx = Math.tan(pitch * Math.PI / 180);
            const sy = Math.tan(roll * Math.PI / 180);
            const magnitude = Math.hypot(sx,sy);
            const half = 0.5 * Math.atan(magnitude);
            const scale = Math.sin(half) / magnitude;
            const floor = doc.querySelector('geom[name="floor"]');
            floor.setAttribute('quat',[Math.cos(half),sy*scale,-sx*scale,0].join(' '));
            for (const terrain of doc.querySelectorAll('geom[hfield]')) terrain.remove();
            const q = key.getAttribute('qpos').trim().split(/\s+/).map(Number);
            const ball = q.length - 7;
            const normalZ = Math.cos(2 * half);
            q[2] += sx*q[0]+sy*q[1];
            q[ball+2] = q[ball+2]/normalZ + sx*q[ball]+sy*q[ball+1];
            key.setAttribute('qpos',q.join(' '));
          }
        }
        return serialize.call(this, doc);
      };
    }, {angles, paired: Boolean(modelBinary)});
    await page.goto(reference, { waitUntil: 'domcontentloaded' });
    await page.waitForFunction(() => window.rl?.sessions?.sitstand && window.rl?.model, null, { timeout: 60000 });
    await page.evaluate(() => { window.freezePollen = true; });
    await page.waitForFunction(async () => {
      const before = window.rl.data.time;
      await new Promise(resolve => setTimeout(resolve, 100));
      return window.rl.data.time === before;
    });
    const capture = await page.evaluate(collect, {feedback});
    if (modelBinary) {
      const modelData = await page.evaluate(() => {
        const { model, mujoco } = window.rl;
        const path = '/tmp/rumoca-reference.mjb';
        mujoco.mj_saveModel(model, path, null);
        const bytes = mujoco.FS.readFile(path);
        mujoco.FS.unlink(path);
        return bytes.toBase64();
      });
      const bytes = Buffer.from(modelData, 'base64');
      capture.modelSha256 = createHash('sha256').update(bytes).digest('hex');
      await writeFile(modelBinary, bytes);
    }
    if (feedback) capture.policy.files = Object.fromEntries(await Promise.all(
      [...policyFiles].map(async ([file, hash]) => [file, await hash])));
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
