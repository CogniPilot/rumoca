// SPDX-License-Identifier: Apache-2.0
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
