// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {dirname, join, resolve} from 'node:path';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {convexMesh, hullSha256, meshPose as pose, rotate, transform} from './native-convex-mesh.mjs';

const options = process.argv.slice(2).filter(arg => arg.startsWith('--'));
const [mjb, mujoco, archive, microduckWeb, jco] = process.argv.slice(2).filter(arg => !arg.startsWith('--'));
assert(jco && options.every(option => option === '--fixture-only'),
  'Usage: node check-ocean-solid-plank-manifold.mjs REFERENCE.mjb MUJOCO.js PROBE.fmu MICRODUCK_WEB JCO_MODULE [--fixture-only]');
// MuJoCo 4.1.0 contacts at the five touchdown probes of the boardwalk comparison.
const fixture = JSON.parse(await readFile(join(dirname(fileURLToPath(import.meta.url)),
  'ocean-solid-plank-contacts.json'), 'utf8'));
const version = JSON.parse(await readFile(join(dirname(resolve(mujoco)), 'package.json'), 'utf8')).version;
assert.equal(version, fixture.mujoco, 'Check against the MuJoCo release that recorded the fixture');
// The five probes give 23 contacts in 7 plank-foot cases; an emptied fixture fails here.
assert.deepEqual([fixture.cases.length, fixture.cases.reduce((sum, c) => sum + c.contacts.length, 0)], [7, 23]);
const live = !options.includes('--fixture-only');
const {default: loadMuJoCo} = await import(pathToFileURL(resolve(mujoco)));
const {buildFmu, writeBuildFiles} = await import(pathToFileURL(resolve(microduckWeb, 'scripts/build-fmu.mjs')));
const {openFmuSession} = await import(pathToFileURL(resolve(microduckWeb, 'site/fmu-session.js')));

const names = (label, n) => Array.from({length: n}, (_, i) => `${label}[${i + 1}]`);
const indexed = (label, a) => Object.fromEntries(names(label, a.length).map((key, i) => [key, a[i]]));
const matrix = (label, a) => Object.fromEntries(a.flatMap((row, i) =>
  row.map((x, j) => [`${label}[${i + 1},${j + 1}]`, x])));
const distance = (a, b) => Math.hypot(...a.map((x, i) => x - b[i]));

const q0 = [0.11999999999999744,0,0.118123452781286,1,0,0,0,0,-0.0873,-0.4579,-0.0049,0.453,
  0.3491,0.3491,0,0,0,0,0.0873,0.4579,0.0049,-0.453];
// Hold the first policy target of the articulated Ocean reference for all 100 substeps.
const target = [-0.017101550102233888,-0.08405913378596307,-0.46394818686842915,0.09060832659006118,
  0.2976673214435578,0.2507841381788254,0.2778198930978775,-0.036540403962135315,-0.047441840171813965,
  0,0.04300731718540192,0.12139736752510072,0.4908754967242479,-0.024508856108784678,-0.294740682721138];

function topology(label, mesh, faceCount, indexCount, rotation) {
  const offsets = [1], indices = [], normals = [];
  for (const face of mesh.faces) {
    indices.push(...face.indices);
    offsets.push(indices.length + 1);
    normals.push(rotation ? rotate(face.normal, rotation) : face.normal);
  }
  assert(offsets.length <= faceCount + 1 && indices.length <= indexCount);
  while (offsets.length < faceCount + 1) {
    offsets.push(indices.length + 1);
    normals.push([0,0,0]);
  }
  while (indices.length < indexCount) indices.push(1);
  return {...indexed(label + 'Offsets', offsets), ...indexed(label + 'Indices', indices), ...matrix(label + 'Normals', normals)};
}

function capture(data, feet, boards) {
  const contacts = [];
  for (let i = 0; i < data.ncon; ++i) {
    const c = data.contact.get(i);
    const [board, foot] = c.geom;
    assert(boards.includes(board) && feet.includes(foot) && c.dim === 3,
      'Expected three-dimensional feet versus planks in this reference tape');
    contacts.push({board, foot, gap: c.dist, point: Array.from(c.pos), normal: Array.from(c.frame.slice(0, 3))});
  }
  return {q: Array.from(data.qpos), feet: feet.map(foot => pose(data, foot)), contacts};
}

const mj = await loadMuJoCo();
const vfs = new mj.MjVFS();
const staging = await mkdtemp(join(tmpdir(), 'rumoca-solid-plank-'));
let model, data, session;
try {
  vfs.addBuffer('reference.mjb', await readFile(mjb));
  model = mj.MjModel.from_binary_path('reference.mjb', vfs);
  data = new mj.MjData(model);
  const id = name => mj.mj_name2id(model, mj.mjtObj.mjOBJ_GEOM.value, name);
  const boards = ['board_0', 'board_1'].map(id);
  const feet = ['left_foot_collision', 'right_foot_collision'].map(id);
  assert([...boards, ...feet].every(geom => geom >= 0));
  mj.mj_forward(model, data);
  // The model must place the same plank and foot hulls that recorded the fixture.
  for (const [geom, digest] of Object.entries(fixture.hulls))
    assert.equal(hullSha256(model, id(geom), geom.startsWith('board_') ? pose(data, id(geom)) : undefined), digest,
      `${geom} differs from the hull that recorded the fixture`);
  assert(fixture.cases.every(c => c.board in fixture.hulls && c.foot in fixture.hulls));
  const {index, files} = await buildFmu(await readFile(archive), {jco: resolve(jco)});
  await writeBuildFiles(staging, files);
  const counts = [0,0,0,0,0];
  const errors = {point: 0, gap: 0, normal: 0};
  // Open the probe for one plank and one foot hull, as the model's packed topology gives them.
  async function openProbe(board, foot) {
    const boardMesh = convexMesh(model, board), boardPose = pose(data, board);
    assert.equal(boardMesh.vertices.length, 8);
    const footMesh = convexMesh(model, foot);
    const params = {
      ...matrix('board', boardMesh.vertices.map(p => transform(p, boardPose))),
      ...topology('board', boardMesh, 6, 24, boardPose.rotation),
      ...matrix('foot', Array.from({length:1343}, (_, i) => footMesh.vertices[i] ?? footMesh.vertices[0])),
      ...topology('foot', footMesh, 2432, 7534),
    };
    session = await openFmuSession({index, base: pathToFileURL(staging + '/'), parameters: params,
      fetch: async url => new Response(await readFile(new URL(url)))});
    const inputs = session.bind_inputs(JSON.stringify([...names('origin', 3), ...Object.keys(matrix('rotation', [[0,0,0],[0,0,0],[0,0,0]]))]));
    const outputs = session.bind_outputs(JSON.stringify(['gap', 'count', ...Object.keys(matrix('p', [[0,0,0],[0,0,0],[0,0,0],[0,0,0]])),
      ...names('n', 3), 'converged', ...names('g', 4)]));
    let step = 0;
    return ({origin, rotation}) => {
      session.write_bound(inputs, Float64Array.from([...origin, ...rotation]));
      session.advance_to(++step * 0.005);
      const values = session.read_bound(outputs);
      assert.equal(values[17], 1, `Unconverged convex query at step ${step}`);
      return {count: values[1], normal: Array.from(values.slice(14, 17)),
        contacts: Array.from({length: values[1]}, (_, j) => ({point: Array.from(values.slice(2+3*j, 5+3*j)), gap: values[18+j]}))};
    };
  }
  // Every contact must match in order: its point, its own gap, and the normal.
  function compare(actual, expected, where) {
    assert.equal(actual.count, expected.length, `Witness count ${where}`);
    ++counts[actual.count];
    for (const [j, witness] of expected.entries()) {
      errors.point = Math.max(errors.point, distance(actual.contacts[j].point, witness.point));
      errors.gap = Math.max(errors.gap, Math.abs(actual.contacts[j].gap - witness.gap));
      errors.normal = Math.max(errors.normal, distance(actual.normal, witness.normal));
    }
  }
  for (const {label, board, foot, footPose, contacts} of fixture.cases) {
    const query = await openProbe(id(board), id(foot));
    compare(query(footPose), contacts, `at ${label}, ${board}, ${foot}`);
    session.free();
    session = undefined;
  }
  const fixtureContacts = counts.slice();
  // The live tape replays the Ocean reference itself and needs its 22-coordinate model.
  if (live) {
    assert.deepEqual([model.nq, model.nv, model.nu, model.opt.timestep], [22, 21, 15, 0.005]);
    data.qpos.set(q0);
    data.ctrl.set(target);
    const frames = [];
    for (let i = 0; i <= 100; ++i) {
      mj.mj_forward(model, data);
      frames.push(capture(data, feet, boards));
      assert.equal(data.nefc, 14 + 4 * data.ncon, 'Reference contains unrelated constraint rows');
      if (i < 100) mj.mj_step(model, data);
    }
    const placements = [
      [[0,0,0],[0,0,0]], [[0.205,0,0],[0,0,0]], [[0.199,0,-0.0002],[0,0.1,0]],
      [[0.123,0.59,0.0002],[-0.04,0,0]], [[0.115,-0.59,-0.001],[0.05,0,0]], [[0,0,0.03],[0,0,0]],
    ];
    for (const [offset, axisAngle] of placements) {
      const q = frames[3].q.slice();
      q.splice(0, 3, ...offset.map((x, i) => q[i] + x));
      const angle = Math.hypot(...axisAngle);
      if (angle > 0) q.splice(3, 4, Math.cos(angle/2), ...axisAngle.map(x => x*Math.sin(angle/2)/angle));
      data.qpos.set(q);
      mj.mj_forward(model, data);
      frames.push(capture(data, feet, boards));
    }
    for (const board of boards) {
      for (const [f, foot] of feet.entries()) {
        const query = await openProbe(board, foot);
        for (const [i, frame] of frames.entries()) {
          const expected = frame.contacts.filter(c => c.foot === foot && c.board === board);
          compare(query(frame.feet[f]), expected, `at frame ${i}, board ${board}, foot ${foot}`);
        }
        session.free();
        session = undefined;
      }
    }
    assert(counts.every((count, i) => count > fixtureContacts[i]), 'Exercise every contact count from zero through four');
  }
  for (const [name, error] of Object.entries(errors)) assert(error < 2e-10, `Reference ${name} error ${error}`);
  console.log(JSON.stringify({mujoco: version, fixtureCases: fixture.cases.length, live, counts, errors}));
} finally {
  session?.free();
  data?.delete();
  model?.delete();
  vfs.delete();
  await rm(staging, {recursive: true, force: true});
}
