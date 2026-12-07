// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import { readFile, writeFile } from 'node:fs/promises';
import { groundGeometryBindings } from './pack-ground-geometry.mjs';

// Compiled geoms and owners of the pinned Pollen browser model. Body zero is
// the MuJoCo world. Ocean numbers its trunk as body one and adds a jaw hinge.
const pollenHullOwners = [2, 4, 6, 7, 11, 11, 11, 13, 15, 16];
const pollenHeadBody = 11;
const pollenLowerJawGeom = 12;
const oceanJawBody = 11;

function quaternionProduct([w, x, y, z], [a, b, c, d]) {
  return [
    w * a - x * b - y * c - z * d,
    w * b + x * a + y * d - z * c,
    w * c - x * d + y * a + z * b,
    w * d + x * c - y * b + z * a,
  ];
}

function attachLowerJawHull(mesh) {
  // Match ArticulatedMechanics.geometry's closed jaw mount. The arm end and
  // unit direction that locate the hinge use the calibrated jawToHead rotation.
  const arm = [-0.00809334, 0, -0.0777383];
  const jawLength = 0.03;
  const [w, y] = [0.704015, 0.710185];
  const normSquared = w ** 2 + y ** 2;
  const cosine = (w ** 2 - y ** 2) / normSquared;
  const sine = 2 * w * y / normSquared;
  const jawOriginInHead = [arm[0] - cosine * jawLength, 0, arm[2] + sine * jawLength];

  // Use the hinge frame's x basis from mountRotation. Apply its inverse to
  // preserve the world pose of the Pollen hull at the Ocean jaw's zero angle.
  const inverseMountAngle = -Math.atan2(0.9999619310944591, -0.00872561527001331);
  const inverseMount = [Math.cos(inverseMountAngle / 2), 0, Math.sin(inverseMountAngle / 2), 0];
  const mount = mesh.mountPosition.map((value, axis) => value - jawOriginInHead[axis]);
  const [a, b, c, d] = inverseMount;
  const rotated = quaternionProduct(quaternionProduct(inverseMount, [0, ...mount]), [a, -b, -c, -d]);
  return {
    ...mesh,
    body: oceanJawBody,
    mountPosition: rotated.slice(1),
    mountOrientation: quaternionProduct(inverseMount, mesh.mountOrientation),
  };
}

function finiteVector(values, length) {
  return Array.isArray(values) && values.length === length && values.every(Number.isFinite);
}

function validIndex(index, size) {
  return Number.isInteger(index) && index >= 1 && index <= size;
}

function oceanMeshes(reference) {
  assert(reference.nq === 28 && reference.nv === 26, 'Expected the pinned Pollen browser model');
  const meshes = reference.groundGeometry?.meshes;
  assert(Array.isArray(meshes) && meshes.length === pollenHullOwners.length,
    'Expected ten Pollen collision hulls in capture.groundGeometry.meshes');
  return meshes.map((mesh, index) => {
    const geom = index + 7;
    assert(mesh.geom === geom && mesh.body === pollenHullOwners[index],
      `Expected Pollen collision geom ${geom} on body ${pollenHullOwners[index]}`);
    assert(finiteVector(mesh.mountPosition, 3) && finiteVector(mesh.mountOrientation, 4)
      && Number.isFinite(mesh.radius) && mesh.radius > 0, `Invalid mount or radius for collision geom ${geom}`);
    const vertexCount = mesh.vertices?.length / 3;
    assert(Number.isInteger(vertexCount) && vertexCount >= 4 && finiteVector(mesh.vertices, 3 * vertexCount),
      `Invalid vertices for collision geom ${geom}`);
    assert(Array.isArray(mesh.hull) && mesh.hull.length >= 4 && mesh.hull.every(({ vertex, neighbors }) =>
      validIndex(vertex, vertexCount) && Array.isArray(neighbors) && neighbors.length >= 3
      && neighbors.every(neighbor => validIndex(neighbor, mesh.hull.length))),
    `Invalid hull adjacency for collision geom ${geom}`);
    if (geom === pollenLowerJawGeom) return attachLowerJawHull(mesh);
    return { ...mesh, body: mesh.body <= pollenHeadBody ? mesh.body - 1 : mesh.body };
  });
}

const [capturePath, outputPath, ...extra] = process.argv.slice(2);
if (!capturePath || !outputPath || extra.length) {
  throw new Error('Usage: node pack-ocean-microduck-hulls.mjs POLLEN_CAPTURE.json MicroDuckBoardwalkHulls.json');
}

const reference = JSON.parse(await readFile(capturePath, 'utf8'));
const bindings = groundGeometryBindings(oceanMeshes(reference));
const geometry = Object.fromEntries(bindings.map(([name, , values]) => [name, values]));
assert.equal(geometry.vertices.length / 3, 6160, 'Expected MicroDuckBoardwalkPlant.vertexCount');
assert.equal(geometry.neighbor.length, 36840, 'Expected MicroDuckBoardwalkPlant.edgeCount');

const parameters = {};
for (const [name, dimensions, values] of bindings) {
  const columns = dimensions[1];
  for (const [index, value] of values.entries()) {
    const subscript = columns === undefined
      ? index + 1
      : `${Math.floor(index / columns) + 1},${index % columns + 1}`;
    parameters[`plant.${name}[${subscript}]`] = value;
  }
}
await writeFile(outputPath, JSON.stringify(parameters));
