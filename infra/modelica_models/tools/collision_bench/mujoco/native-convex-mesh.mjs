// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';

export function meshPose(data, geom) {
  return {
    origin: Array.from(data.geom_xpos.slice(3 * geom, 3 * geom + 3)),
    rotation: Array.from(data.geom_xmat.slice(9 * geom, 9 * geom + 9)),
  };
}

export const rotate = (p, r) => p.map((_, i) => r[3*i]*p[0] + r[3*i+1]*p[1] + r[3*i+2]*p[2]);
export const transform = (p, {origin, rotation}) => rotate(p, rotation).map((x, i) => origin[i] + x);

export function convexMesh(model, geom) {
  const mesh = model.geom_dataid[geom];
  const vertexStart = model.mesh_vertadr[mesh];
  const graph = model.mesh_graphadr[mesh];
  const count = graph < 0 ? model.mesh_vertnum[mesh] : model.mesh_graph[graph];
  const vertexIds = Array.from({length: count}, (_, i) =>
    graph < 0 ? i : model.mesh_graph[graph + 2 + count + i]);
  const packedIds = new Map(vertexIds.map((id, i) => [id, i + 1]));
  const vertices = vertexIds.map(id => Array.from(model.mesh_vert.slice(3 * (vertexStart + id), 3 * (vertexStart + id + 1))));
  const faceStart = model.mesh_polyadr[mesh];
  const faces = Array.from({length: model.mesh_polynum[mesh]}, (_, i) => {
    const face = faceStart + i;
    const start = model.mesh_polyvertadr[face];
    const indices = Array.from(model.mesh_polyvert.slice(start, start + model.mesh_polyvertnum[face]), id => packedIds.get(id));
    assert(indices.every(Number.isInteger), 'Face refers to a vertex outside its convex hull');
    return {indices, normal: Array.from(model.mesh_polynormal.slice(3 * face, 3 * face + 3))};
  });
  const vertexFaces = vertexIds.map(id => {
    const vertex = vertexStart + id;
    const first = model.mesh_polymapadr[vertex];
    const length = model.mesh_polymapnum[vertex];
    return Array.from(model.mesh_polymap.slice(first, first + length), face => face + 1);
  });
  for (const [i, polygons] of vertexFaces.entries()) {
    assert(polygons.every(face => faces[face - 1]?.indices.includes(i + 1)),
      'Convex vertex incidence is inconsistent with native face cycles');
  }
  return {vertices, faces, vertexFaces};
}

// SHA-256 of a geom's convex hull as a contact query sees it: its vertices,
// placed by pose when one is given, and its polygons.
export function hullSha256(model, geom, pose) {
  const {vertices, faces} = convexMesh(model, geom);
  const placed = pose ? vertices.map(p => transform(p, pose)) : vertices;
  return createHash('sha256').update(JSON.stringify([placed, faces])).digest('hex');
}
