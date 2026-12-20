// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';

export function groundGeometryBindings(meshes) {
  const vertices = [];
  const edgeStart = [];
  const neighbor = [];
  const firstVertex = [];
  for (const mesh of meshes) {
    const vertexBase = edgeStart.length;
    firstVertex.push(vertexBase + 1);
    for (const vertex of mesh.hull) {
      edgeStart.push(neighbor.length + 1);
      vertices.push(...mesh.vertices.slice(3 * (vertex.vertex - 1), 3 * vertex.vertex));
      for (const adjacent of vertex.neighbors) neighbor.push(vertexBase + adjacent);
    }
  }
  edgeStart.push(neighbor.length + 1);
  return [
    ['vertices', [edgeStart.length - 1, 3], vertices],
    ['edgeStart', [edgeStart.length], edgeStart],
    ['neighbor', [neighbor.length], neighbor],
    ['firstVertex', [meshes.length], firstVertex],
    ['bodyIndex', [meshes.length], meshes.map(mesh => mesh.body)],
    ['meshMount', [meshes.length, 3], meshes.flatMap(mesh => mesh.mountPosition)],
    ['meshOrientation', [meshes.length, 4], meshes.flatMap(mesh => mesh.mountOrientation)],
    ['meshRadius', [meshes.length], meshes.map(mesh => mesh.radius)],
  ];
}

export function wallTopologyBindings(model, meshes) {
  const firstPolygon = [];
  const polygonFirstVertex = [];
  const polygonVertex = [];
  const polygonNormal = [];
  for (const { geom, hull } of meshes) {
    const mesh = model.geom_dataid[geom];
    const first = model.mesh_polyadr[mesh];
    const count = model.mesh_polynum[mesh];
    const localIndex = new Map(hull.map(({ vertex }, i) => [vertex - 1, i + 1]));
    firstPolygon.push(polygonFirstVertex.length + 1);
    for (let face = first; face < first + count; face++) {
      polygonFirstVertex.push(polygonVertex.length + 1);
      polygonNormal.push(...model.mesh_polynormal.slice(3 * face, 3 * face + 3));
      const offset = model.mesh_polyvertadr[face];
      const size = model.mesh_polyvertnum[face];
      // MuJoCo's order: counterclockwise about the outward normal.
      for (let vertex = offset; vertex < offset + size; vertex++) {
        const index = localIndex.get(model.mesh_polyvert[vertex]);
        assert(index, `Geometry ${geom} polygon references a vertex outside its convex hull`);
        polygonVertex.push(index);
      }
    }
  }
  firstPolygon.push(polygonFirstVertex.length + 1);
  polygonFirstVertex.push(polygonVertex.length + 1);
  assert.equal(firstPolygon.length, 11);
  assert.equal(polygonFirstVertex.length, 10830);
  assert.equal(polygonVertex.length, 33858);
  assert.equal(polygonNormal.length, 10829 * 3);
  return [
    ['wallTopology.meshFirstPolygon', [11], firstPolygon],
    ['wallTopology.polygonFirstVertex', [10830], polygonFirstVertex],
    ['wallTopology.polygonVertex', [33858], polygonVertex],
    ['wallTopology.polygonNormal', [10829, 3], polygonNormal],
  ];
}
