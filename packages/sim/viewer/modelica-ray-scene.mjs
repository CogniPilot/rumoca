// Cache ray geometry in mesh space. Each frame has a separate hierarchy over world-space object bounds.
export const triangleWidth = 24;

function point(matrix, at, x, y, z) {
  return [
    matrix[at] * x + matrix[at + 4] * y + matrix[at + 8] * z + matrix[at + 12],
    matrix[at + 1] * x + matrix[at + 5] * y + matrix[at + 9] * z + matrix[at + 13],
    matrix[at + 2] * x + matrix[at + 6] * y + matrix[at + 10] * z + matrix[at + 14],
  ];
}

function visibleMeshes(scene, camera, ordering) {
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
  return meshes.sort((a, b) => ordering.ranks.get(a) - ordering.ranks.get(b));
}

function writeFaces(data, span, mesh, attributes, sand, layer, tint, alphaCutoff, blendOpacity) {
  const {positions, index, uv, colors} = attributes;
  let at = span.first * triangleWidth;
  const stop = span.last * triangleWidth;
  for (let instance = 0; instance < span.instances && at < stop; instance++) {
    const instanceColor = mesh.instanceColor;
    const instanceTint = instanceColor ? [
      instanceColor.getX(instance), instanceColor.getY(instance), instanceColor.getZ(instance),
    ] : [1, 1, 1];
    for (let face = span.start; face < span.end && at < stop; face += 3) {
      let red = 0, green = 0, blue = 0;
      for (let vertex = 0; vertex < 3; vertex++) {
        const offset = face + vertex;
        const i = index ? index.getX(offset) : offset;
        const x = positions.getX(i), y = positions.getY(i), z = positions.getZ(i);
        const [east, north, up] = mesh.isInstancedMesh ?
          point(mesh.instanceMatrix.array, 16 * instance, x, y, z) : [x, y, z];
        const to = at + 4 * vertex, coord = at + 16 + 2 * vertex;
        data[to] = east;
        data[to + 1] = north;
        data[to + 2] = up;
        data[coord] = uv?.getX(i) ?? 0;
        data[coord + 1] = uv?.getY(i) ?? 0;
        if (colors) {
          red += colors.getX(i);
          green += colors.getY(i);
          blue += colors.getZ(i);
        }
      }
      // Round each tint multiplication at the same point as the packed triangle format.
      data[at + 12] = colors ? Math.fround(tint[0]) * (red / 3) : tint[0];
      data[at + 13] = colors ? Math.fround(tint[1]) * (green / 3) : tint[1];
      data[at + 14] = colors ? Math.fround(tint[2]) * (blue / 3) : tint[2];
      for (let channel = 0; channel < 3; channel++) data[at + 12 + channel] *= instanceTint[channel];
      data[at + 3] = alphaCutoff;
      data[at + 7] = layer;
      data[at + 11] = Number(sand);
      data[at + 15] = tint[3];
      data[at + 23] = blendOpacity;
      at += triangleWidth;
    }
  }
}

function spanRevision(mesh, attributes, sand, layer, tint, alphaCutoff, blendOpacity) {
  const tracked = [...Object.values(attributes), mesh.instanceMatrix, mesh.instanceColor];
  return [...tracked.flatMap(attribute => [attribute, attribute?.version ?? attribute?.data?.version]),
    sand, layer, alphaCutoff, blendOpacity, ...tint];
}

function updateChunk(chunk, mesh, attributes, span, sand, layer, tint, alphaCutoff, blendOpacity) {
  const count = span.last;
  const revision = spanRevision(mesh, attributes, sand, layer, tint, alphaCutoff, blendOpacity);
  if (chunk?.start !== span.start || chunk.end !== span.end || chunk.data.length !== count * triangleWidth) {
    const data = new Float32Array(count * triangleWidth);
    writeFaces(data, span, mesh, attributes, sand, layer, tint, alphaCutoff, blendOpacity);
    return {start: span.start, end: span.end, data, revision, hierarchy: rayTriangleHierarchy(data), changed: true};
  }
  chunk.changed = revision.some((value, i) => value !== chunk.revision[i]);
  if (chunk.changed) {
    chunk.revision = revision;
    writeFaces(chunk.data, span, mesh, attributes, sand, layer, tint, alphaCutoff, blendOpacity);
    refitRayHierarchy(chunk.hierarchy, chunk.data);
  }
  return chunk;
}

export function createRayScene(limit, textureLayer) {
  const ordering = {ranks: new WeakMap(), next: 0};
  const cache = new WeakMap();
  return {
    capture(scene, camera) {
      const objects = [];
      let count = 0;
      for (const mesh of visibleMeshes(scene, camera, ordering)) {
        if (count === limit) break;
        const {geometry, material} = mesh;
        const positions = geometry.getAttribute('position'), index = geometry.getIndex();
        const uv = geometry.getAttribute('uv');
        const first = geometry.drawRange.start;
        const last = Math.min(first + geometry.drawRange.count, index?.count ?? positions.count);
        const groups = Array.isArray(material) ? geometry.groups : [{start: first, count: last - first, materialIndex: 0}];
        const instances = mesh.isInstancedMesh ? mesh.count : 1;
        let chunks = cache.get(mesh);
        if (!chunks) cache.set(mesh, chunks = []);
        for (let i = 0; i < groups.length && count < limit; i++) {
          const group = groups[i];
          const surface = Array.isArray(material) ? material[group.materialIndex] : material;
          if (!surface?.visible || surface.isShaderMaterial || surface.opacity < .1) continue;
          const start = Math.max(first, group.start);
          const faces = Math.max(0, Math.floor((Math.min(last, group.start + group.count) - start) / 3));
          const included = Math.min(limit - count, faces * instances);
          if (!included) continue;
          const terrain = surface.userData?.terrainTextures;
          const sand = Boolean(terrain?.ready?.value);
          const layer = textureLayer(sand ? terrain.sand : uv && surface.map);
          // Skip holes in transparent map-backed geometry, including the bow number cards.
          const alphaCutoff = Math.max(surface.alphaTest ?? 0, surface.transparent && layer ? .005 : 0);
          const blendOpacity = surface.transparent ? surface.opacity : -1;
          const print = uv && surface.userData?.surfaceAppearance?.print;
          const printLayer = print ? textureLayer(print.map) : 0;
          const color = surface.color;
          const tint = [color?.r ?? .5, color?.g ?? .5, color?.b ?? .5,
            (surface.emissiveIntensity ?? 0) * (surface.emissive?.getHex() ? 1 : 0)];
          const attributes = {positions, index, uv, colors: surface.vertexColors ? geometry.getAttribute('color') : undefined};
          const span = {start, end: start + 3 * faces, instances, first: 0, last: included};
          const chunk = chunks[i] = updateChunk(chunks[i], mesh, attributes, span, sand, layer, tint, alphaCutoff, blendOpacity);
          objects.push({chunk, mesh, printLayer, printRegion: printLayer ? print.uv : undefined});
          count += included;
        }
      }
      return {objects, count};
    },
  };
}

// Transform the eight corners of each local root with interval arithmetic.
export function rayObjectBounds(objects) {
  const bounds = new Float32Array(objects.length * triangleWidth);
  for (let i = 0; i < objects.length; i++) {
    const {chunk, mesh} = objects[i];
    const local = chunk.hierarchy.nodes, matrix = mesh.matrixWorld.elements;
    const at = i * triangleWidth;
    for (let axis = 0; axis < 3; axis++) {
      let low = matrix[12 + axis], high = low;
      for (let component = 0; component < 3; component++) {
        const scale = matrix[4 * component + axis];
        low += scale * local[component + (scale < 0 ? 4 : 0)];
        high += scale * local[component + (scale < 0 ? 0 : 4)];
      }
      // Include rounding in the GPU's Float32 world transformation.
      const padding = Math.max(1, Math.abs(low), Math.abs(high)) * 2e-6;
      bounds[at + axis] = low - padding;
      bounds[at + 4 + axis] = high + padding;
      bounds[at + 8 + axis] = (low + high) * .5;
    }
  }
  return bounds;
}

export function rayTriangleHierarchy(triangles, leafSize = 8) {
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
    if (last - first <= leafSize || depth === 28) return node;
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
    build(first, split, depth + 1);
    nodes[8 * node + 7] = -build(split, last, depth + 1);
    // An internal node stores the escape index and the second child. The first child follows it.
    nodes[8 * node + 3] = nodes.length / 8;
    return node;
  }
  if (count) build(0, count, 0);
  return {nodes: new Float32Array(nodes), order};
}

function refitRayHierarchy({nodes, order}, triangles) {
  // Children appear after their parents in the packed tree.
  for (let at = nodes.length - 8; at >= 0; at -= 8) {
    const first = nodes[at + 3], count = nodes[at + 7];
    for (let axis = 0; axis < 3; axis++) {
      let low = Infinity, high = -Infinity;
      if (count < 0) {
        const a = at + 8 + axis, b = -count * 8 + axis;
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
