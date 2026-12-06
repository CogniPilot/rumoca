// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';

const jawJoint = 10;
export const viewerBodies = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 12, 13, 14, 15, 16];

function inertiaAtCenter(rig, body) {
  const spatial = rig.slice(36 * (body - 1), 36 * body);
  const mass = spatial[21];
  assert(mass > 0);
  const center = [spatial[16], spatial[5], spatial[9]].map(value => value / mass);
  const squaredDistance = center.reduce((sum, value) => sum + value * value, 0);
  const inertia = (row, col) => spatial[6 * row + col] - mass * (
    Number(row === col) * squaredDistance - center[row] * center[col]
  );
  return {
    mass, center,
    tensor: [inertia(0, 0), inertia(1, 1), inertia(2, 2), inertia(0, 1), inertia(0, 2), inertia(1, 2)],
  };
}

export function jawCalibration({position, rotation, axis, armature, spatial, range, gravity}) {
  assert.deepEqual(axis, [0, 1, 0], 'The articulated jaw rotates about its local y axis');
  assert(Math.abs(rotation[4] - 1) < 1e-14 && Math.abs(rotation[6] + rotation[2]) < 1e-14,
    'The calibrated jaw mount is a rotation about y');
  const angle = Math.atan2(rotation[2], rotation[0]);
  return {
    inertia: inertiaAtCenter(spatial, jawJoint + 1), head: inertiaAtCenter(spatial, jawJoint),
    position, rotation: [Math.cos(angle / 2), 0, Math.sin(angle / 2), 0],
    axis, armature, range, gravity,
  };
}

// Serialized into Playwright to edit MJCF with the browser XML DOM. Preserve
// the closed pose of the existing Pollen lower-jaw mesh in its new body frame.
export function attachOceanJaw({xml, jaw, deckOnly}) {
  const doc = new DOMParser().parseFromString(xml, 'text/xml');
  if (doc.querySelector('parsererror')) throw Error('Cannot parse the boardwalk MJCF');
  const world = doc.querySelector('worldbody');
  const head = world.querySelector('body[name="jaw_soft"]');
  const lowerHull = head.querySelector('geom[mesh="jaw"]');
  const actuators = doc.querySelector('actuator');
  const headServo = actuators.querySelector('position[name="head_roll"]');
  const jointName = 'ocean_jaw_hinge';
  const update = (node, fields) => {
    for (const [name, value] of Object.entries(fields)) {
      node.setAttribute(name, Array.isArray(value) ? value.join(' ') : value);
    }
    return node;
  };
  const append = (parent, name, fields) => parent.appendChild(update(doc.createElement(name), fields));
  const inertiaFields = ({mass, center, tensor}) => ({mass, pos: center, fullinertia: tensor});
  const product = ([w, x, y, z], [a, b, c, d]) => [
    w * a - x * b - y * c - z * d, w * b + x * a + y * d - z * c,
    w * c - x * d + y * a + z * b, w * d + x * c - y * b + z * a,
  ];
  const [w, x, y, z] = jaw.rotation;
  const inverse = [w, -x, -y, -z];
  const attribute = name => lowerHull.getAttribute(name).trim().split(/\s+/).map(Number);
  const delta = attribute('pos').map((value, axis) => value - jaw.position[axis]);
  update(lowerHull, {
    pos: product(product(inverse, [0, ...delta]), jaw.rotation).slice(1),
    quat: product(inverse, attribute('quat')),
  });
  update(head.querySelector('inertial'), inertiaFields(jaw.head));
  const body = append(head, 'body', {name: 'ocean_jaw', pos: jaw.position, quat: jaw.rotation});
  append(body, 'joint', {
    name: jointName, type: 'hinge', class: 'chosen_actuator', axis: jaw.axis,
    range: jaw.range, armature: jaw.armature, frictionloss: 0,
  });
  append(body, 'inertial', inertiaFields(jaw.inertia));
  body.appendChild(lowerHull);
  headServo.after(update(headServo.cloneNode(false), {name: jointName, joint: jointName}));
  update(doc.querySelector('option'), {gravity: jaw.gravity});
  if (deckOnly) {
    for (const geom of world.querySelectorAll('geom')) {
      const ground = geom.getAttribute('name')?.startsWith('board_');
      const hull = geom.getAttribute('class') === 'collision';
      update(geom, {contype: ground ? 1 : hull ? 2 : 0, conaffinity: ground ? 2 : hull ? 1 : 0});
    }
  }
  return new XMLSerializer().serializeToString(doc);
}

export function verifyOceanRobot(model, pinned, jaw) {
  assert.deepEqual([model.nq, model.nv, model.nu], [22, 21, 15]);
  const compare = (field, stride, before, after) => {
    assert.deepEqual(Array.from(model[field].slice(stride * after, stride * (after + 1))),
      Array.from(pinned[field].slice(stride * before, stride * (before + 1))), field);
  };
  for (const [index, body] of viewerBodies.entries()) {
    compare('body_pos', 3, index + 1, body);
    compare('body_quat', 4, index + 1, body);
    if (index + 1 !== jawJoint) {
      compare('body_mass', 1, index + 1, body);
      for (const field of ['body_inertia', 'body_ipos']) compare(field, 3, index + 1, body);
      compare('body_iquat', 4, index + 1, body);
    }
  }
  for (let dof = 0; dof < 20; dof++) {
    for (const field of ['dof_armature', 'dof_damping', 'dof_frictionloss']) {
      compare(field, 1, dof, dof + Number(dof >= jawJoint + 5));
    }
  }
  for (let servo = 0; servo < 14; servo++) {
    for (const [field, stride] of [['actuator_gainprm', 10], ['actuator_biasprm', 10],
      ['actuator_gear', 6], ['actuator_ctrlrange', 2], ['actuator_forcerange', 2]]) {
      compare(field, stride, servo, servo + Number(servo >= jawJoint - 1));
    }
  }
  for (const field of ['solver', 'jacobian', 'cone', 'iterations', 'tolerance',
    'ls_iterations', 'ls_tolerance', 'timestep', 'integrator']) {
    assert.equal(model.opt[field], pinned.opt[field], field);
  }
  assert.equal(model.body_mass[jawJoint + 1], jaw.inertia.mass);
  assert.equal(model.dof_armature[jawJoint + 5], jaw.armature);
  assert.deepEqual(Array.from(model.jnt_axis.slice(3 * jawJoint, 3 * (jawJoint + 1))), jaw.axis);
}
