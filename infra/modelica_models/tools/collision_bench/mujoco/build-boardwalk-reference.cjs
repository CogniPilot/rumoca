// SPDX-License-Identifier: Apache-2.0
// Build the MuJoCo side of a paired boardwalk benchmark from both original assets.
const assert = require('node:assert/strict');
const {readFile, writeFile} = require('node:fs/promises');
const {basename, join, resolve} = require('node:path');
const {pathToFileURL} = require('node:url');
const {chromium} = require('playwright');

// Weld duplicated render vertices within this mesh, then take connected components
// so the real plank thickness, clipped bridge ends, and gaps survive in MJCF.
function connectedSolids({points, indices}) {
  const parent = points.map((_, i) => i);
  const unique = new Map();
  function root(i) {
    while (parent[i] !== i) {
      parent[i] = parent[parent[i]];
      i = parent[i];
    }
    return i;
  }
  for (const [i, point] of points.entries()) {
    const key = point.join(',');
    if (unique.has(key)) parent[i] = unique.get(key);
    else unique.set(key, i);
  }
  for (let i = 0; i < indices.length; i += 3) {
    const r = root(indices[i]);
    parent[root(indices[i+1])] = r;
    parent[root(indices[i+2])] = r;
  }
  const solids = new Map();
  for (const vertex of unique.values()) {
    const r = root(vertex);
    if (!solids.has(r)) solids.set(r, []);
    solids.get(r).push(points[vertex]);
  }
  return [...solids.values()];
}

// Keep the robot inertials, constraints and actuators exactly as supplied by Pollen.
// Reference capture uses the same visual-mesh removal. Only the external scene changes.
function sceneXml({source, solids, includeBall}) {
  const doc = new DOMParser().parseFromString(source, 'application/xml');
  if (doc.querySelector('parsererror')) throw Error('Invalid Pollen MJCF');
  const tree = doc.documentElement;
  const asset = tree.querySelector('asset');
  const world = tree.querySelector('worldbody');
  function add(parent, name, attributes = {}) {
    const e = doc.createElement(name);
    for (const [key, value] of Object.entries(attributes)) e.setAttribute(key, value);
    return parent.appendChild(e);
  }
  doc.querySelectorAll('geom[class="visual"]').forEach(e => e.remove());
  const used = new Set([...world.querySelectorAll('geom[mesh]')].map(e => e.getAttribute('mesh')));
  const files = [];
  for (const m of asset.querySelectorAll('mesh')) {
    const file = m.getAttribute('file').split('/').at(-1);
    if (!used.has(m.getAttribute('name') ?? file.replace(/\.stl$/i, ''))) m.remove();
    else {files.push(file); m.setAttribute('file', file);}
  }
  tree.querySelector('compiler').removeAttribute('meshdir');
  add(tree, 'option', {timestep: .005, jacobian: 'dense', solver: 'Newton', integrator: 'Euler',
    cone: 'pyramidal', iterations: 24, ls_iterations: 56, tolerance: 1e-13, ls_tolerance: 1e-13});
  solids.forEach((vertices, i) => {
    const name = 'board_' + i;
    const center = [0,1,2].map(axis => vertices.reduce((sum, v) => sum + v[axis], 0) / vertices.length);
    add(asset, 'mesh', {name, vertex: vertices.flatMap(v => v.map((x,j) => x-center[j])).join(' ')});
    add(world, 'geom', {name, type: 'mesh', mesh: name, pos: center.join(' ')});
  });
  if (includeBall) {
    const ball = add(world, 'body', {name: 'ball', pos: '50 0 0.05'});
    add(ball, 'freejoint', {name: 'ball_freejoint'});
    add(ball, 'geom', {name: 'ball_geom', type: 'sphere', size: .05, mass: .03,
      friction: '0.4 0.01 0.003', solref: '0.03 0.4', condim: 6});
  }
  return {xml: new XMLSerializer().serializeToString(doc), files};
}

function verifyPlant(model, reference) {
  assert.deepEqual([model.nq,model.nv,model.nu], [28,26,14]);
  for (const field of ['body_mass','body_inertia','body_pos','body_quat','jnt_axis','dof_armature',
    'dof_damping','dof_frictionloss','actuator_gainprm','actuator_biasprm','actuator_gear',
    'actuator_ctrlrange','actuator_forcerange']) {
    assert.deepEqual(Array.from(model[field]), Array.from(reference[field]), field);
  }
  for (const key of ['solver','jacobian','cone','iterations','tolerance','ls_iterations',
    'ls_tolerance','timestep','integrator']) assert.equal(model.opt[key], reference.opt[key], key);
}

async function buildBoardwalkReference({glb, robot, mujoco, pinned, output, jaw, deckOnly = false}) {
  const {loadBoardwalk} = await import('./extract-ocean-boardwalk.mjs');
  const {attachOceanJaw, verifyOceanRobot} = await import('./ocean-microduck-jaw.mjs');
  const {mesh} = await loadBoardwalk(glb);
  const walk = connectedSolids(mesh('Walkable planks'));
  const bridge = connectedSolids(mesh('Helipad footbridge')).filter(vertices =>
    Math.abs(Math.max(...vertices.map(p => p[2]))) < 1e-5);
  assert.equal(walk.length, 184);
  assert.equal(bridge.length, 12);
  const solids = [...walk,...bridge];
  const browser = await chromium.launch({executablePath: process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE});
  let scene;
  try {
    const page = await browser.newPage();
    scene = await page.evaluate(sceneXml, {
      source: await readFile(join(robot, 'robot_allcollisions.xml'), 'utf8'), solids, includeBall: !jaw,
    });
    if (jaw) scene.xml = await page.evaluate(attachOceanJaw, {xml: scene.xml, jaw, deckOnly});
  } finally {await browser.close();}
  const {default: loadMujoco} = await import(pathToFileURL(resolve(mujoco, 'mujoco.js')));
  const mj = await loadMujoco();
  const vfs = new mj.MjVFS();
  let model, reference;
  try {
    for (const file of scene.files) vfs.addBuffer(file, await readFile(join(robot, 'meshes', basename(file))));
    vfs.addBuffer('reference.mjb', await readFile(pinned));
    reference = mj.MjModel.from_binary_path('reference.mjb', vfs);
    model = mj.MjModel.from_xml_string(scene.xml, vfs);
    const inertia = jaw ? {
      source: 'Rumoca plant FMU calibration', bodies: jaw.bodies.length,
      originalPollenLinks: verifyOceanRobot(model, reference, jaw),
    } : null;
    if (!jaw) verifyPlant(model, reference);
    mj.mj_saveModel(model, '/deck.mjb', null);
    await writeFile(output, mj.FS.readFile('/deck.mjb'));
    return {planks:walk.length, bridgePieces:bridge.length, geometries:model.ngeom, nq:model.nq, nv:model.nv, nu:model.nu,
      ...(inertia ? {inertia} : {})};
  } finally {model?.delete();reference?.delete();vfs.delete();}
}

module.exports = {buildBoardwalkReference};

if (require.main === module) {
  const [glb, robot, mujoco, pinned, output] = process.argv.slice(2);
  assert(output, 'Usage: node build-boardwalk-reference.cjs BOARDWALK.glb POLLEN_MJLAB MUJOCO_PACKAGE REFERENCE.mjb OUTPUT.mjb');
  buildBoardwalkReference({glb, robot, mujoco, pinned, output})
    .then(result => console.log(JSON.stringify(result)))
    .catch(error => {console.error(error);process.exitCode = 1;});
}
