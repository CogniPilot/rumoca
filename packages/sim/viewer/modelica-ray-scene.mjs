// Flatten the visible presentation geometry for the experimental ray viewport.
// The intersection code consumes ENU vertices and never uses renderer objects.
const triangleWidth = 24;

function point(matrix, at, x, y, z) {
  return [
    matrix[at] * x + matrix[at + 4] * y + matrix[at + 8] * z + matrix[at + 12],
    matrix[at + 1] * x + matrix[at + 5] * y + matrix[at + 9] * z + matrix[at + 13],
    matrix[at + 2] * x + matrix[at + 6] * y + matrix[at + 10] * z + matrix[at + 14],
  ];
}

export function collectRayTriangles(scene, camera, limit, textureLayer, ordering) {
  scene.updateWorldMatrix(true, true);
  const meshes = [];
  scene.traverseVisible(object => {
    if (object.isMesh && camera.layers.test(object.layers) && object.geometry.getAttribute('position')) meshes.push(object);
  });
  // Draw from the camera outward when the preview's triangle budget is full.
  const eye = camera.matrixWorld.elements;
  const distance = object => {
    const m = object.matrixWorld.elements;
    return (m[12] - eye[12]) ** 2 + (m[13] - eye[13]) ** 2 + (m[14] - eye[14]) ** 2;
  };
  const unseen = meshes.filter(mesh => !ordering.ranks.has(mesh));
  unseen.sort((a, b) => distance(a) - distance(b));
  for (const mesh of unseen) ordering.ranks.set(mesh, ordering.next++);
  // Keep the same triangle offsets while objects move so the BVH can be refit.
  meshes.sort((a, b) => ordering.ranks.get(a) - ordering.ranks.get(b));
  const data = new Float32Array(limit * triangleWidth);
  const spans = [];
  const snapshot = () => ({triangles: data.subarray(0, count * triangleWidth), layout: spans.join(',')});
  let count = 0;
  for (const mesh of meshes) {
    const {geometry, material, instanceMatrix, instanceColor} = mesh;
    const positions = geometry.getAttribute('position'), index = geometry.getIndex();
    const uv = geometry.getAttribute('uv'), colors = geometry.getAttribute('color');
    const available = index?.count ?? positions.count;
    const start = geometry.drawRange.start, end = Math.min(start + geometry.drawRange.count, available);
    const groups = Array.isArray(material) ? geometry.groups : [{start, count: end - start, materialIndex: 0}];
    function transform(vertex, instance) {
      const local = [positions.getX(vertex), positions.getY(vertex), positions.getZ(vertex)];
      const placed = instanceMatrix ? point(instanceMatrix.array, 16 * instance, ...local) : local;
      return point(mesh.matrixWorld.elements, 0, ...placed);
    }
    for (const group of groups) {
      const surface = Array.isArray(material) ? material[group.materialIndex] : material;
      if (!surface?.visible || surface.isShaderMaterial || surface.opacity < .1) continue;
      spans.push(ordering.ranks.get(mesh), geometry.id, group.start, group.count, start, end, mesh.count ?? 1);
      const terrain = surface.userData?.terrainTextures;
      const sand = Boolean(terrain?.ready?.value);
      const layer = textureLayer(sand ? terrain.sand : uv && surface.map);
      const color = surface.color;
      const tint = [color?.r ?? .5, color?.g ?? .5, color?.b ?? .5,
        (surface.emissiveIntensity ?? 0) * (surface.emissive?.getHex() ? 1 : 0)];
      for (let instance = 0; instance < (mesh.isInstancedMesh ? mesh.count : 1); instance++) {
        for (let face = Math.max(start, group.start); face + 2 < Math.min(end, group.start + group.count); face += 3) {
          const at = count++ * triangleWidth;
          const vertexColor = [0, 0, 0];
          for (let vertex = 0; vertex < 3; vertex++) {
            const offset = face + vertex;
            const i = index ? index.getX(offset) : offset;
            const [east, north, up] = transform(i, instance);
            data.set([east, north, up], at + 4 * vertex);
            const coord = sand ? [east * .10, north * .10] : [uv?.getX(i) ?? 0, uv?.getY(i) ?? 0];
            data.set(coord, at + 16 + 2 * vertex);
            if (surface.vertexColors && colors) {
              vertexColor[0] += colors.getX(i);
              vertexColor[1] += colors.getY(i);
              vertexColor[2] += colors.getZ(i);
            }
          }
          data[at + 3] = surface.alphaTest ?? 0;
          data[at + 7] = layer;
          data.set(tint, at + 12);
          if (surface.vertexColors && colors) {
            for (let channel = 0; channel < 3; channel++) data[at + 12 + channel] *= vertexColor[channel] / 3;
          }
          if (instanceColor) {
            data[at + 12] *= instanceColor.getX(instance);
            data[at + 13] *= instanceColor.getY(instance);
            data[at + 14] *= instanceColor.getZ(instance);
          }
          if (count === limit) return snapshot();
        }
      }
    }
  }
  return snapshot();
}

export function rayTriangleHierarchy(triangles) {
  const count = triangles.length / triangleWidth;
  const order = new Uint32Array(count);
  const centroids = new Float32Array(count * 3);
  const nodes = [];
  for (let i = 0; i < count; i++) {
    order[i] = i;
    for (let a = 0; a < 3; a++) {
      const at = i * triangleWidth + a;
      centroids[3 * i + a] = (triangles[at] + triangles[at + 4] + triangles[at + 8]) / 3;
    }
  }
  function build(first, last, depth) {
    const min = [Infinity, Infinity, Infinity], max = [-Infinity, -Infinity, -Infinity];
    const centerMin = [...min], centerMax = [...max];
    for (let i = first; i < last; i++) {
      const vertex = order[i], at = triangleWidth * vertex;
      for (let a = 0; a < 3; a++) {
        min[a] = Math.min(min[a], triangles[at + a], triangles[at + 4 + a], triangles[at + 8 + a]);
        max[a] = Math.max(max[a], triangles[at + a], triangles[at + 4 + a], triangles[at + 8 + a]);
        const center = centroids[3 * vertex + a];
        centerMin[a] = Math.min(centerMin[a], center);
        centerMax[a] = Math.max(centerMax[a], center);
      }
    }
    const node = nodes.length / 8;
    nodes.push(...min, first, ...max, last - first);
    if (last - first <= 8 || depth === 28) return node;
    const span = centerMax.map((value, axis) => value - centerMin[axis]);
    const axis = span.indexOf(Math.max(...span)), pivot = (centerMin[axis] + centerMax[axis]) / 2;
    let split = first;
    for (let i = first; i < last; i++) {
      if (centroids[3 * order[i] + axis] < pivot) {
        const previous = order[split];
        order[split++] = order[i];
        order[i] = previous;
      }
    }
    if (split === first || split === last) split = (first + last) >> 1;
    nodes[8 * node + 3] = build(first, split, depth + 1);
    nodes[8 * node + 7] = -build(split, last, depth + 1);
    return node;
  }
  if (count) build(0, count, 0);
  return {nodes: new Float32Array(nodes), order};
}

export function refitRayHierarchy(nodes, order, triangles) {
  for (let at = nodes.length - 8; at >= 0; at -= 8) {
    const first = nodes[at + 3], count = nodes[at + 7];
    for (let axis = 0; axis < 3; axis++) {
      let low = Infinity, high = -Infinity;
      if (count < 0) {
        const a = first * 8 + axis, b = -count * 8 + axis;
        low = Math.min(nodes[a], nodes[b]);
        high = Math.max(nodes[a + 4], nodes[b + 4]);
      } else {
        for (let i = first; i < first + count; i++) {
          const v = order[i] * triangleWidth + axis;
          low = Math.min(low, triangles[v], triangles[v + 4], triangles[v + 8]);
          high = Math.max(high, triangles[v], triangles[v + 4], triangles[v + 8]);
        }
      }
      nodes[at + axis] = low;
      nodes[at + 4 + axis] = high;
    }
  }
}
