// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';

const jawJoint = 10;
export const viewerBodies = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 12, 13, 14, 15, 16];
const axes = [0, 1, 2];

function tensorFromPrincipal([w, x, y, z], diagonal) {
  const rotation = [
    [1 - 2*(y*y + z*z), 2*(x*y - w*z), 2*(x*z + w*y)],
    [2*(x*y + w*z), 1 - 2*(x*x + z*z), 2*(y*z - w*x)],
    [2*(x*z - w*y), 2*(y*z + w*x), 1 - 2*(x*x + y*y)],
  ];
  const entry = (i, j) => axes.reduce((sum, k) => sum + rotation[i][k]*diagonal[k]*rotation[j][k], 0);
  return [entry(0, 0), entry(1, 1), entry(2, 2), entry(0, 1), entry(0, 2), entry(1, 2)];
}

function maximumDifference(a, b) {
  return Math.max(...a.map((value, i) => Math.abs(value - b[i])));
}

function verifyInertiaTensor(tensor, quat, diagonal) {
  const actual = tensorFromPrincipal(quat, diagonal);
  const scale = Math.max(...tensor.map(Math.abs));
  assert(maximumDifference(actual, tensor) <= 16 * Number.EPSILON * scale,
    'Principal inertia must reconstruct the supplied tensor');
}

export function principalInertia([xx, yy, zz, xy, xz, yz]) {
  // Resolve Jacobi rotations to the tensor's scale before writing MJCF.
  // MuJoCo's fullinertia conversion stops once the rotation cosine is close to 1.
  const tensor = [xx, yy, zz, xy, xz, yz];
  const scale = Math.max(...tensor.map(Math.abs));
  assert(Number.isFinite(scale) && scale > 0, 'Expected finite nonzero inertia');
  const matrix = [[xx, xy, xz], [xy, yy, yz], [xz, yz, zz]];
  const pairs = [[0, 1, 3], [0, 2, 2], [1, 2, 1]];
  let quaternion = [1, 0, 0, 0];
  for (let iteration = 0; iteration < 24; iteration++) {
    const magnitude = ([i, j]) => Math.abs(matrix[i][j]);
    const [p, q, axis] = pairs.reduce((largest, pair) => magnitude(pair) > magnitude(largest) ? pair : largest);
    const offDiagonal = matrix[p][q];
    if (Math.abs(offDiagonal) <= Number.EPSILON * scale) break;
    const tau = (matrix[q][q] - matrix[p][p]) / (2 * offDiagonal);
    const tangent = (tau < 0 ? -1 : 1) / (Math.abs(tau) + Math.hypot(1, tau));
    const cosine = 1 / Math.hypot(1, tangent);
    const sine = tangent * cosine;
    const r = 3 - p - q;
    const pr = matrix[p][r];
    const qr = matrix[q][r];
    matrix[p][r] = matrix[r][p] = cosine * pr - sine * qr;
    matrix[q][r] = matrix[r][q] = sine * pr + cosine * qr;
    matrix[p][p] -= tangent * offDiagonal;
    matrix[q][q] += tangent * offDiagonal;
    matrix[p][q] = matrix[q][p] = 0;

    // The half-angle sine retains small rotations when the cosine rounds to 1.
    const scalar = Math.sqrt((1 + cosine) / 2);
    const increment = [scalar, 0, 0, 0];
    increment[axis] = (axis === 2 ? 1 : -1) * sine / (2 * scalar);
    const [w, x, y, z] = quaternion;
    const [u, i, j, k] = increment;
    quaternion = [
      w*u - x*i - y*j - z*k, w*i + x*u + y*k - z*j,
      w*j - x*k + y*u + z*i, w*k + x*j - y*i + z*u,
    ];
  }
  const norm = Math.hypot(...quaternion);
  const quat = quaternion.map(value => value / norm);
  const diaginertia = axes.map(i => matrix[i][i]);
  assert(diaginertia.every(value => value > 0), 'Expected a positive definite inertia tensor');
  verifyInertiaTensor(tensor, quat, diaginertia);
  return {quat, diaginertia};
}

function inertiaAtCenter(rig, body) {
  const spatial = rig.slice(36 * (body - 1), 36 * body);
  const mass = spatial[21];
  assert(mass > 0);
  const center = [spatial[16], spatial[5], spatial[9]].map(value => value / mass);
  const squaredDistance = center.reduce((sum, value) => sum + value * value, 0);
  const inertia = (row, col) => spatial[6 * row + col] - mass * (
    Number(row === col) * squaredDistance - center[row] * center[col]
  );
  const tensor = [inertia(0, 0), inertia(1, 1), inertia(2, 2), inertia(0, 1), inertia(0, 2), inertia(1, 2)];
  return {mass, center, tensor, principal: principalInertia(tensor)};
}

export function jawCalibration({position, rotation, axis, armature, spatial, range, gravity}) {
  assert.deepEqual(axis, [0, 1, 0], 'The articulated jaw rotates about its local y axis');
  assert(Math.abs(rotation[4] - 1) < 1e-14 && Math.abs(rotation[6] + rotation[2]) < 1e-14,
    'The calibrated jaw mount is a rotation about y');
  const angle = Math.atan2(rotation[2], rotation[0]);
  assert.equal(spatial.length, 16 * 36, 'Expected one calibrated spatial inertia per articulated body');
  return {
    bodies: Array.from({length: 16}, (_, i) => inertiaAtCenter(spatial, i + 1)),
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
  const inertiaFields = ({mass, center, principal}) => ({mass, pos: center, ...principal});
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
  const body = append(head, 'body', {name: 'ocean_jaw', pos: jaw.position, quat: jaw.rotation});
  append(body, 'joint', {
    name: jointName, type: 'hinge', class: 'chosen_actuator', axis: jaw.axis,
    range: jaw.range, armature: jaw.armature, frictionloss: 0,
  });
  append(body, 'inertial', {});
  body.appendChild(lowerHull);
  const bodies = Array.from(world.querySelectorAll('body'));
  if (bodies.length !== jaw.bodies.length) throw Error('Unexpected Ocean articulated body count');
  for (const [i, link] of bodies.entries()) {
    const inertial = link.querySelector(':scope > inertial');
    inertial.removeAttribute('fullinertia');
    update(inertial, inertiaFields(jaw.bodies[i]));
  }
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
    const parent = pinned.body_parentid[index + 1];
    assert.equal(model.body_parentid[body], parent ? viewerBodies[parent - 1] : 0);
    compare('jnt_axis', 3, index, body - 1);
    compare('jnt_range', 2, index, body - 1);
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
  for (const [i, expected] of jaw.bodies.entries()) {
    const id = i + 1;
    assert.equal(model.body_mass[id], expected.mass);
    assert.deepEqual(Array.from(model.body_ipos.slice(3 * id, 3 * (id + 1))), expected.center);
    verifyInertiaTensor(expected.tensor, model.body_iquat.slice(4 * id, 4 * id + 4),
      model.body_inertia.slice(3 * id, 3 * id + 3));
  }
  assert.equal(model.dof_armature[jawJoint + 5], jaw.armature);
  assert.deepEqual(Array.from(model.jnt_axis.slice(3 * jawJoint, 3 * (jawJoint + 1))), jaw.axis);
  return pinnedInertiaDifferences(pinned, jaw);
}

function pinnedInertiaDifferences(pinned, jaw) {
  return viewerBodies.flatMap((id, i) => {
    // Pollen's original head combines the two Ocean head and jaw links.
    if (id === jawJoint) return [];
    const pinnedId = i + 1;
    const {mass, center, tensor} = jaw.bodies[id - 1];
    const pinnedTensor = tensorFromPrincipal(pinned.body_iquat.slice(4 * pinnedId, 4 * (pinnedId + 1)),
      pinned.body_inertia.slice(3 * pinnedId, 3 * (pinnedId + 1)));
    return [{
      pinnedBody: pinnedId, oceanBody: id,
      massDifferenceKg: Math.abs(mass - pinned.body_mass[pinnedId]),
      centerMaxDifferenceMeters: maximumDifference(center, pinned.body_ipos.slice(3 * pinnedId, 3 * (pinnedId + 1))),
      tensorMaxDifferenceKgM2: maximumDifference(tensor, pinnedTensor),
    }];
  });
}
