// Cache ray geometry in mesh space. Each frame has a separate hierarchy over world-space object bounds.
import {isSpawnedModel} from './model-spawn.mjs';
import {presentedGeometry} from './presented-geometry.mjs';
import {Matrix4, StaticDrawUsage} from './vendor/three.module.mjs';

export const triangleWidth = 24;

function sharesInstanceGeometry(mesh, faces) {
  return mesh.isInstancedMesh && mesh.count > 1 && faces >= 32 &&
    mesh.instanceMatrix.usage === StaticDrawUsage;
}

function sceneryPriority(mesh) {
  if (!mesh.userData.sceneryDetail) return 1;
  const {geometry} = mesh;
  const vertices = geometry.getIndex()?.count ?? geometry.getAttribute('position').count;
  const faces = Math.min(geometry.drawRange.count, vertices - geometry.drawRange.start) / 3;
  // Admit repeated details before nearby meshes that would consume the remaining budget.
  return sharesInstanceGeometry(mesh, faces) ? 2 : 0;
}

function point(matrix, at, x, y, z) {
  return [
    matrix[at] * x + matrix[at + 4] * y + matrix[at + 8] * z + matrix[at + 12],
    matrix[at + 1] * x + matrix[at + 5] * y + matrix[at + 9] * z + matrix[at + 13],
    matrix[at + 2] * x + matrix[at + 6] * y + matrix[at + 10] * z + matrix[at + 14],
  ];
}

function visibleMeshes(scene, camera, ordering) {
  scene.updateWorldMatrix(true, true);
  const meshes = [], priorities = new Map();
  const modelParts = new WeakSet();
  scene.traverseVisible(object => {
    if (isSpawnedModel(object) || modelParts.has(object.parent)) modelParts.add(object);
    // The raster reveal's temporary wireframe shell is not another surface.
    if (object.isMesh && !object.userData.spawnWire && camera.layers.test(object.layers) &&
        object.geometry.getAttribute('position')) {
      meshes.push(object);
      priorities.set(object, modelParts.has(object) ? 3 : sceneryPriority(object));
    }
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
  // Admit the world silhouettes before dense detail batches can consume the scenery budget.
  meshes.sort((a, b) => priorities.get(b) - priorities.get(a) ||
    ordering.ranks.get(a) - ordering.ranks.get(b));
  return {meshes, modelParts};
}

function writeFaces(data, span, mesh, attributes, sand, layer, tint, alphaCutoff, blendOpacity) {
  const {positions, index, uv, colors} = attributes;
  let at = span.first * triangleWidth;
  const stop = span.last * triangleWidth;
  for (let instance = 0; instance < span.instances && at < stop; instance++) {
    const instanceColor = span.expandInstances ? mesh.instanceColor : undefined;
    const instanceTint = instanceColor ? [
      instanceColor.getX(instance), instanceColor.getY(instance), instanceColor.getZ(instance),
    ] : [1, 1, 1];
    for (let face = span.start; face < span.end && at < stop; face += 3) {
      let red = 0, green = 0, blue = 0;
      for (let vertex = 0; vertex < 3; vertex++) {
        const offset = face + vertex;
        const i = index ? index.getX(offset) : offset;
        const x = positions.getX(i), y = positions.getY(i), z = positions.getZ(i);
        const [east, north, up] = span.expandInstances ?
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

function spanRevision(mesh, attributes, span, sand, layer, tint, alphaCutoff, blendOpacity) {
  const tracked = Object.values(attributes);
  if (span.expandInstances) tracked.push(mesh.instanceMatrix, mesh.instanceColor);
  return [...tracked.flatMap(attribute => [attribute, attribute?.version ?? attribute?.data?.version]),
    span.expandInstances, sand, layer, alphaCutoff, blendOpacity, ...tint];
}

function updateChunk(chunk, mesh, attributes, span, sand, layer, tint, alphaCutoff, blendOpacity) {
  const count = span.last;
  const revision = spanRevision(mesh, attributes, span, sand, layer, tint, alphaCutoff, blendOpacity);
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

function instancePlacements() {
  const cache = new WeakMap(), local = new Matrix4();
  return mesh => {
    const matrixVersion = mesh.instanceMatrix.version, colorVersion = mesh.instanceColor?.version;
    const previous = cache.get(mesh);
    if (previous?.placements.length === mesh.count && previous.matrixVersion === matrixVersion &&
        previous.colorVersion === colorVersion && previous.origin.equals(mesh.matrixWorld)) return previous.placements;
    const placements = [];
    for (let i = 0; i < mesh.count; i++) {
      mesh.getMatrixAt(i, local);
      const world = new Matrix4().multiplyMatrices(mesh.matrixWorld, local);
      const color = mesh.instanceColor;
      const instanceTint = color ? [color.getX(i), color.getY(i), color.getZ(i)] : [1, 1, 1];
      placements.push({world, inverseWorld: world.clone().invert(), instanceTint});
    }
    cache.set(mesh, {placements, matrixVersion, colorVersion, origin: mesh.matrixWorld.clone()});
    return placements;
  };
}

export function createRayScene(limit, textureLayer, sceneryLimit = limit) {
  const ordering = {ranks: new WeakMap(), next: 0};
  const cache = new WeakMap();
  const sharedObjects = new WeakMap();
  const meshGeometry = presentedGeometry({normals: false});
  const placementsOf = instancePlacements();
  return {
    capture(scene, camera) {
      const objects = [];
      let count = 0, sceneryCount = 0;
      const {meshes, modelParts} = visibleMeshes(scene, camera, ordering);
      for (const mesh of meshes) {
        const model = modelParts.has(mesh);
        const available = model ? limit - count : Math.min(limit - count, sceneryLimit - sceneryCount);
        if (available <= 0) break;
        const {geometry, material} = mesh;
        const index = geometry.getIndex(), source = geometry.getAttribute('position');
        const uv = geometry.getAttribute('uv');
        const first = geometry.drawRange.start;
        const last = Math.min(first + geometry.drawRange.count, index?.count ?? source.count);
        const groups = Array.isArray(material) ? geometry.groups : [{start: first, count: last - first, materialIndex: 0}];
        const instances = mesh.isInstancedMesh ? mesh.count : 1;
        let chunks = cache.get(mesh);
        if (!chunks) cache.set(mesh, chunks = []);
        let remaining = available;
        let positions;
        for (let i = 0; i < groups.length && remaining > 0; i++) {
          const group = groups[i];
          const surface = Array.isArray(material) ? material[group.materialIndex] : material;
          if (!surface?.visible || surface.isShaderMaterial || surface.opacity < .1) continue;
          const start = Math.max(first, group.start);
          const faces = Math.max(0, Math.floor((Math.min(last, group.start + group.count) - start) / 3));
          const shared = faces <= remaining && sharesInstanceGeometry(mesh, faces);
          const included = Math.min(remaining, shared ? faces : faces * instances);
          if (!included) continue;
          positions ??= meshGeometry(mesh).getAttribute('position');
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
          const span = {start, end: start + 3 * faces, instances: shared ? 1 : instances,
            expandInstances: mesh.isInstancedMesh && !shared, first: 0, last: included};
          const chunk = chunks[i] = updateChunk(chunks[i], mesh, attributes, span, sand, layer, tint, alphaCutoff, blendOpacity);
          const object = {chunk, mesh, printLayer, printRegion: printLayer ? print.uv : undefined};
          if (shared) {
            const placements = placementsOf(mesh);
            let saved = sharedObjects.get(chunk);
            if (saved?.placements !== placements || saved.printLayer !== printLayer || saved.printRegion !== object.printRegion) {
              saved = {placements, printLayer, printRegion: object.printRegion,
                objects: placements.map(placement => ({...object, ...placement}))};
              sharedObjects.set(chunk, saved);
            }
            for (const placement of saved.objects) objects.push(placement);
          } else objects.push(object);
          remaining -= included;
        }
        count += available - remaining;
        if (!model) sceneryCount += available - remaining;
      }
      return {objects, count};
    },
  };
}

const sharedObjectBounds = new WeakMap();

// Transform the eight corners of each local root with interval arithmetic.
export function rayObjectBounds(objects) {
  const bounds = new Float32Array(objects.length * triangleWidth);
  for (let i = 0; i < objects.length; i++) {
    const object = objects[i];
    const at = i * triangleWidth;
    const {chunk, mesh, world = mesh.matrixWorld} = object;
    const saved = object.world && sharedObjectBounds.get(object);
    if (saved?.revision === chunk.revision) {
      bounds.set(saved.bounds, at);
      continue;
    }
    const local = chunk.hierarchy.nodes, matrix = world.elements;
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
    if (object.world) sharedObjectBounds.set(object, {revision: chunk.revision, bounds: bounds.slice(at, at + 11)});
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

export function refitRayHierarchy({nodes, order}, triangles) {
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
