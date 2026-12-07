// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {readFile, writeFile} from 'node:fs/promises';
import {resolve} from 'node:path';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {convexMesh, meshPose, rotate, transform} from './native-convex-mesh.mjs';

function bounds(vertices) {
  const columns = [0,1,2].map(axis => vertices.map(v => v[axis]));
  return [...columns.map(x => Math.min(...x)), ...columns.map(x => Math.max(...x))];
}

function flatten(params, name, values, prefix = []) {
  if (Array.isArray(values)) {
    values.forEach((value, i) => flatten(params, name, value, [...prefix, i + 1]));
  } else {
    assert(Number.isFinite(values), `${name} contains a non-finite value`);
    params[`plant.${name}${prefix.length ? `[${prefix.join(',')}]`: ''}`] = values;
  }
}

function packSolids(meshes) {
  const faceOffsets = [], faceVertex = [], faceNormal = [], vertices = [], centers = [], boxes = [];
  for (const {mesh, pose} of meshes) {
    const hull = mesh.vertices.map(v => transform(v, pose));
    assert(hull.length <= 14 && mesh.faces.length <= 8);
    const offsets = [1], indices = [], normals = [];
    for (const face of mesh.faces) {
      assert(face.indices.length >= 3 && face.indices.length <= 4, 'Deck polygon exceeds the solid face capacity');
      indices.push(...face.indices);
      offsets.push(indices.length + 1);
      normals.push(rotate(face.normal, pose.rotation));
    }
    assert(indices.length <= 28);
    while (hull.length < 14) hull.push(hull[0]);
    while (indices.length < 28) indices.push(1);
    while (offsets.length < 9) {
      offsets.push(offsets.at(-1));
      normals.push([0,0,0]);
    }
    vertices.push(hull);
    centers.push(pose.origin);
    boxes.push(bounds(hull));
    faceOffsets.push(offsets);
    faceVertex.push(indices);
    faceNormal.push(normals);
  }
  return {vertices, centers, boxes, faceOffsets, faceVertex, faceNormal};
}

function packRobot(model, meshes) {
  const vertices = [], boxes = [], owners = [], mounts = [], orientations = [];
  const meshVertexFirst = [], vertexFaceFirst = [], vertexFace = [];
  const faceOffsets = [], faceVertex = [], faceNormal = [];
  let maxIncidence = 0, maxFaceVertices = 0;
  for (const {geom, mesh} of meshes) {
    meshVertexFirst.push(vertices.length + 1);
    vertices.push(...mesh.vertices);
    boxes.push(bounds(mesh.vertices));
    owners.push(model.geom_bodyid[geom]);
    mounts.push(Array.from(model.geom_pos.slice(3 * geom, 3 * geom + 3)));
    orientations.push(Array.from(model.geom_quat.slice(4 * geom, 4 * geom + 4)));
    const faceBase = faceOffsets.length;
    for (const indices of mesh.vertexFaces) {
      maxIncidence = Math.max(maxIncidence, indices.length);
      vertexFaceFirst.push(vertexFace.length + 1);
      vertexFace.push(...indices.map(face => faceBase + face));
    }
    for (const face of mesh.faces) {
      maxFaceVertices = Math.max(maxFaceVertices, face.indices.length);
      faceOffsets.push(faceVertex.length + 1);
      faceVertex.push(...face.indices);
      faceNormal.push(face.normal);
    }
  }
  meshVertexFirst.push(vertices.length + 1);
  vertexFaceFirst.push(vertexFace.length + 1);
  faceOffsets.push(faceVertex.length + 1);
  return {vertices, boxes, owners, mounts, orientations, meshVertexFirst, vertexFaceFirst,
    vertexFace, faceOffsets, faceVertex, faceNormal, maxIncidence, maxFaceVertices};
}

export function packBoardwalkSolids(mj, model) {
  assert.deepEqual([model.nq, model.nv, model.nu], [22,21,15]);
  const ordinals = Array.from({length: model.ngeom}, (_, i) => i);
  const boards = ordinals.filter(i => mj.mj_id2name(model, mj.mjtObj.mjOBJ_GEOM.value, i)?.startsWith('board_'));
  const active = ordinals.filter(i => model.geom_bodyid[i] > 0 && boards.some(board =>
    (model.geom_contype[i] & model.geom_conaffinity[board]) !== 0 ||
    (model.geom_contype[board] & model.geom_conaffinity[i]) !== 0));
  assert.equal(boards.length, 196);
  assert.equal(active.length, 10);
  for (const geom of [...boards, ...active]) {
    assert.equal(model.geom_type[geom], mj.mjtGeom.mjGEOM_MESH.value, 'Expected finite convex meshes');
    assert.equal(model.geom_condim[geom], 3, 'The boardwalk plant uses three-dimensional point contacts');
    assert.equal(model.geom_priority[geom], 0);
    assert.equal(model.geom_margin[geom], 0);
    assert.deepEqual(Array.from(model.geom_friction.slice(3 * geom, 3 * geom + 3)), [1,0.005,0.0001]);
    assert.deepEqual(Array.from(model.geom_solref.slice(2 * geom, 2 * geom + 2)), [0.02,1]);
    assert.deepEqual(Array.from(model.geom_solimp.slice(5 * geom, 5 * geom + 5)), [0.9,0.95,0.001,0.5,2]);
  }
  const data = new mj.MjData(model);
  let solids;
  try {
    mj.mj_forward(model, data);
    solids = packSolids(boards.map(geom => ({mesh: convexMesh(model, geom), pose: meshPose(data, geom)})));
  } finally {
    data.delete();
  }
  const robot = packRobot(model, active.map(geom => ({geom, mesh: convexMesh(model, geom)})));
  const parameters = {};
  for (const [name, values] of Object.entries(solids)) flatten(parameters, 'solidDeck.' + name, values);
  for (const [name, values] of Object.entries(robot)) {
    if (name !== 'maxIncidence' && name !== 'maxFaceVertices') flatten(parameters, 'solidRobot.' + name, values);
  }
  const dimensions = {
    planks: boards.length, meshCount: active.length, vertexCount: robot.vertices.length,
    faceCount: robot.faceNormal.length, faceIndices: robot.faceVertex.length, vertexFaceIndices: robot.vertexFace.length,
    maximumFaceVertices: robot.maxFaceVertices, maximumIncidence: robot.maxIncidence,
  };
  return {parameters, dimensions};
}

if (process.argv[1] && fileURLToPath(import.meta.url) === resolve(process.argv[1])) {
  const [archive, mujoco, output] = process.argv.slice(2);
  assert(output, 'Usage: node pack-ocean-solid-planks.mjs REFERENCE.mjb MUJOCO.js OUTPUT.json');
  const {default: loadMuJoCo} = await import(pathToFileURL(resolve(mujoco)));
  const mj = await loadMuJoCo();
  const vfs = new mj.MjVFS();
  let model;
  try {
    vfs.addBuffer('reference.mjb', await readFile(archive));
    model = mj.MjModel.from_binary_path('reference.mjb', vfs);
    const {parameters, dimensions} = packBoardwalkSolids(mj, model);
    await writeFile(output, JSON.stringify(parameters));
    console.log(JSON.stringify(dimensions));
  } finally {
    model?.delete();
    vfs.delete();
  }
}
