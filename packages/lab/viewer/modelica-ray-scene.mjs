// Cache ray geometry in mesh space. Each frame has a separate hierarchy over world-space object bounds.
import {reflective} from './generated/scene-projections.mjs';
import {isSpawnedModel} from './model-spawn.mjs';
import {presentedGeometry} from './presented-geometry.mjs';
import {Matrix4, StaticDrawUsage} from './frames.mjs';

export const triangleWidth = 24;

function unchanged(values, previous) {
  if (values.length !== previous?.length) return false;
  for (let i=0; i<values.length; i++) if (values[i] !== previous[i]) return false;
  return true;
}

function visibleMeshes(RayHierarchy, scene, camera, ordering, sprayMeshes, limit, sceneryLimit) {
  scene.updateWorldMatrix(true, true);
  const meshes = [], modelParts = new WeakSet();
  if (sprayMeshes) sprayMeshes.length = 0;
  scene.traverseVisible(object => {
    if (isSpawnedModel(object) || modelParts.has(object.parent)) modelParts.add(object);
    if (!object.isMesh || object.userData.spawnWire || !camera.layers.test(object.layers) ||
        !object.geometry.getAttribute('position')) return;
    if (sprayMeshes && object.userData.waterSpray) sprayMeshes.push(object);
    else meshes.push(object);
  });

  const rows = new Float64Array(meshes.length * 16), groups = [], materials = new Map();
  const opacity = surface => surface?.visible && !surface.isShaderMaterial ? surface.opacity : -1;
  const eye = camera.matrixWorld.elements;
  for (let i = 0; i < meshes.length; i++) {
    const mesh = meshes[i], {geometry, material} = mesh, {drawRange} = geometry;
    const rank = ordering.ranks.get(mesh);
    const world = rank === undefined ? mesh.matrixWorld.elements : undefined;
    const multi = Array.isArray(material);
    if (!materials.has(material)) materials.set(material, materials.size);
    rows.set([modelParts.has(mesh), Boolean(mesh.userData.sceneryDetail), Boolean(mesh.isInstancedMesh),
      mesh.count ?? 1, mesh.instanceMatrix?.usage === StaticDrawUsage, drawRange.start, drawRange.count,
      geometry.getIndex()?.count ?? geometry.getAttribute('position').count,
      Boolean(mesh.isSkinnedMesh || mesh.morphTargetInfluences?.length), world?.[12] ?? 0, world?.[13] ?? 0, world?.[14] ?? 0,
      rank ?? -1, multi ? geometry.groups.length : 1, geometry.id, materials.get(material)], i*16);
    if (multi) {
      for (const group of geometry.groups) groups.push(group.start, group.count, opacity(material[group.materialIndex]));
    } else groups.push(drawRange.start, drawRange.count, opacity(material));
  }
  if (unchanged(rows,ordering.rows) && unchanged(groups,ordering.groups)) return {meshes, plan:ordering.plan};
  const plan = RayHierarchy.plan(rows, groups, [eye[12], eye[13], eye[14], limit, sceneryLimit]);
  for (let i = 0; i < plan[1]; i++) ordering.ranks.set(meshes[plan[i+2]], ordering.next++);
  if (!plan[1]) Object.assign(ordering, {rows, groups, plan});
  return {meshes, plan};
}

// The Lab scene already supplies contiguous floats. Three may expose interleaved
// or normalized GLB attributes, whose component accessors decode the host format.
function components(attribute, width) {
  if (!attribute) return [];
  if (attribute.itemSize === width && !attribute.normalized && !attribute.isInterleavedBufferAttribute &&
      !attribute.isFloat16BufferAttribute) return attribute.array;
  const data = new Float32Array(width * attribute.count);
  for (let i=0; i<attribute.count; i++) {
    data[width*i] = attribute.getX(i);
    data[width*i+1] = attribute.getY(i);
    if (width === 3) data[width*i+2] = attribute.getZ(i);
  }
  return data;
}

function placements(RayHierarchy, mesh, origin) {
  return RayHierarchy.placements(origin,mesh.instanceMatrix.array,components(mesh.instanceColor,3),mesh.count);
}

function updateChunk(RayHierarchy, previous, mesh, attributes, settings, expand, build) {
  const [start,end,count] = settings;
  const revision = settings.slice();
  revision.push(expand);
  for (const a of Object.values(attributes)) revision.push(a, a?.version ?? a?.data?.version);
  if (expand) revision.push(mesh.instanceMatrix,mesh.instanceMatrix.version,mesh.instanceColor,mesh.instanceColor?.version);
  const reuse = previous?.start === start && previous.end === end && previous.data.length === count * triangleWidth;
  if (reuse) {
    previous.changed = !unchanged(revision,previous.revision);
    if (!previous.changed) return previous;
  }
  const {positions, index, uv, colors, normals} = attributes;
  const data = RayHierarchy.faces(settings, components(positions,3), index?.array ?? [],
    components(uv,2), components(colors,3), components(normals,3), expand ? placements(RayHierarchy,mesh,[]) : []);
  if (!reuse) return {start, end, data, revision, hierarchy:build(data), changed:true};
  previous.data = data;
  previous.revision = revision;
  previous.hierarchy.nodes = previous.hierarchy.tree.refit(data);
  return previous;
}

function instancePlacements(RayHierarchy) {
  const cache = new WeakMap();
  return mesh => {
    const matrixVersion = mesh.instanceMatrix.version, colorVersion = mesh.instanceColor?.version;
    const previous = cache.get(mesh);
    if (previous?.placements.length === mesh.count && previous.matrixVersion === matrixVersion &&
        previous.colorVersion === colorVersion && previous.origin.equals(mesh.matrixWorld)) return previous.placements;
    const data = placements(RayHierarchy, mesh, mesh.matrixWorld.elements), instances = [];
    for (let at = 0; at < data.length; at += 19) {
      instances.push({world:{elements:data.subarray(at,at+16)}, instanceTint:[data[at+16],data[at+17],data[at+18]]});
    }
    cache.set(mesh, {placements:instances, matrixVersion, colorVersion, origin:mesh.matrixWorld.clone()});
    return instances;
  };
}

export function createRayScene(RayHierarchy, limit, textureLayer, sceneryLimit = limit, leafSize = 4, sectionLimit = 0) {
  const build = data => rayTriangleHierarchy(RayHierarchy, data, leafSize, [], sectionLimit);
  const ordering = {ranks: new WeakMap(), next: 0};
  const cache = new WeakMap(), sharedObjects = new WeakMap();
  const meshGeometry = presentedGeometry({normals:false});
  const placementsOf = instancePlacements(RayHierarchy);
  return {
    capture(scene, camera, sprayMeshes) {
      const {meshes,plan} = visibleMeshes(RayHierarchy,scene,camera,ordering,sprayMeshes,limit,sceneryLimit);
      const objects = [], copies = [];
      let active, positions;
      // Each admitted group names its owner. A rigid clone reuses that owner's
      // hierarchy and finish while retaining its own world transform.
      for (let at = 2 + plan[1]; at < plan.length; at += 7) {
        const id = plan[at], owner = plan[at+1], mesh = meshes[id];
        if (owner !== id) {
          for (const object of copies[owner]) objects.push({...object,mesh});
          continue;
        }
        const i = plan[at+2], shared = Boolean(plan[at+6]);
        const {geometry,material} = mesh;
        const surface = Array.isArray(material) ? material[geometry.groups[i].materialIndex] : material;
        let chunks = cache.get(mesh);
        if (!chunks) cache.set(mesh, chunks = []);
        if (active !== mesh) {
          positions = meshGeometry(mesh).getAttribute('position');
          active = mesh;
        }
        const uv = geometry.getAttribute('uv'), terrain = surface.userData?.terrainTextures;
        const sand = Boolean(terrain?.ready?.value);
        const layer = textureLayer(sand ? terrain.sand : uv && surface.map);
        const print = uv && surface.userData?.surfaceAppearance?.print;
        const printLayer = print ? textureLayer(print.map) : 0;
        const color = surface.color;
        const settings = [plan[at+3],plan[at+4],plan[at+5],color?.r ?? .5,color?.g ?? .5,color?.b ?? .5,
          surface.isMeshBasicMaterial ? -1 : 0,layer,surface.alphaTest ?? 0,Boolean(surface.transparent),surface.opacity,sand];
        const normals = reflective(surface) && positions === geometry.getAttribute('position') ? geometry.getAttribute('normal') : undefined;
        const attributes = {positions,index:geometry.getIndex(),uv,normals,colors:surface.vertexColors ? geometry.getAttribute('color') : undefined};
        const chunk = chunks[i] = updateChunk(RayHierarchy,chunks[i],mesh,attributes,settings,Boolean(mesh.isInstancedMesh && !shared),build);
        const object = {chunk, mesh, surface, printLayer, printRegion: printLayer ? print.uv : undefined};
        if (shared) {
          const placements = placementsOf(mesh);
          let saved = sharedObjects.get(chunk);
          if (saved?.placements !== placements || saved.surface !== surface || saved.printLayer !== printLayer || saved.printRegion !== object.printRegion) {
            saved = {placements,surface,printLayer,printRegion:object.printRegion,
              objects:placements.map(placement => ({...object,...placement}))};
            sharedObjects.set(chunk,saved);
          }
          for (const placement of saved.objects) objects.push(placement);
        } else {
          (copies[id] ??= []).push(object);
          objects.push(object);
        }
      }
      return {objects,count:plan[0]};
    },
  };
}

export function rayObjectFrame(RayHierarchy, objects, camera, eye, width = 0, height = 0) {
  const rows = new Float64Array(objects.length * 32), paths = [];
  let length = 0;
  for (let i = 0; i < objects.length; i++) {
    const {mesh, chunk, world = mesh.matrixWorld} = objects[i];
    const at = i * 32;
    rows.set(world.elements, at);
    rows.set(chunk.hierarchy.nodes.subarray(0,8), at+16);
    if (mesh.userData.instrument || mesh.material?.map?.userData?.instrument) {
      const {geometry} = mesh;
      if (!geometry.boundingBox) geometry.computeBoundingBox();
      const {min, max} = geometry.boundingBox;
      min.toArray(rows, at+24);
      max.toArray(rows, at+27);
      rows[at+30] = 1;
    }
    const path = mesh.userData.coveragePath;
    if (path?.length) {
      rows[at+31] = path.length;
      length += path.length;
      paths.push(path);
    }
  }
  const points = new Float32Array(length);
  let cursor = 0;
  for (const path of paths) {
    points.set(path, cursor);
    cursor += path.length;
  }
  const clip = new Matrix4().multiplyMatrices(camera.projectionMatrix,camera.matrixWorldInverse);
  const frame = RayHierarchy.frame(rows, eye?.toArray() ?? [], clip.elements, camera.near, points, width, height);
  const offset = objects.length * triangleWidth, end = offset + rows.length;
  const flags = frame.subarray(end + 3);
  return {rows, bounds:frame.subarray(0,offset), matrices:frame.subarray(offset,end),
    sampling:frame.subarray(end,end+3), coverage:new Uint32Array(flags.buffer,flags.byteOffset,flags.length)};
}

export function rayTriangleHierarchy(RayHierarchy, data, leafSize, eye = [], sectionLimit = 0) {
  const tree = new RayHierarchy(data, leafSize, eye);
  const ranges = sectionLimit ? tree.divide(sectionLimit) : [];
  return {tree, ranges, nodes:tree.nodes(), order:tree.order()};
}

// The local roots stay resident when the camera or object transforms move.
export function raySections(objects) {
  let count = 0;
  for (const {chunk} of objects) count += chunk.hierarchy.ranges.length / 2 || 1;
  if (count === objects.length) return null;
  const sections = new Float32Array(count * 9);
  let at = 0;
  for (let i = 0; i < objects.length; i++) {
    const {nodes,ranges} = objects[i].chunk.hierarchy;
    for (let j = 0; j < Math.max(1,ranges.length); j += 2) {
      const first = ranges[j] ?? 0;
      sections.set(nodes.subarray(first*8,first*8+8),at);
      sections[at+3] = first;
      sections[at+7] = ranges[j+1] ?? nodes.length/8;
      sections[at+8] = i;
      at += 9;
    }
  }
  return sections;
}

function packTriangles(chunk, packed, triangleOffset) {
  const {data, hierarchy} = chunk;
  for (let i = 0; i < hierarchy.order.length; i++) {
    const source = hierarchy.order[i] * triangleWidth;
    const target = triangleOffset + i * triangleWidth;
    for (let value = 0; value < triangleWidth; value++) packed[target + value] = data[source + value];
  }
}

// Match the power-of-two storage allocations made by the viewport. An object
// changing visibility must not move the rest of the scene through the queue.
const capacity = length => 2 ** Math.ceil(Math.log2(length));

export function createRayGeometryBuffers(update, write) {
  let resident, trianglesUsed = 0, nodesUsed = 0;
  let triangleCapacity = 0, nodeCapacity = 0, scratch = new Float32Array(0);
  function place(chunk) {
    chunk.triangleOffset = trianglesUsed;
    chunk.nodeOffset = nodesUsed;
    trianglesUsed += chunk.data.length;
    nodesUsed += chunk.hierarchy.nodes.length;
  }
  return objects => {
    const chunks = new Set();
    for (const {chunk} of objects) chunks.add(chunk);
    if (resident) {
      for (const chunk of chunks) if (!resident.has(chunk)) place(chunk);
    }
    if (!resident || trianglesUsed > triangleCapacity || nodesUsed > nodeCapacity) {
      resident = new WeakMap();
      trianglesUsed = nodesUsed = 0;
      for (const chunk of chunks) place(chunk);
      triangleCapacity = Math.max(triangleCapacity, capacity(trianglesUsed));
      nodeCapacity = Math.max(nodeCapacity, capacity(nodesUsed));
      const triangles = new Float32Array(trianglesUsed), nodes = new Float32Array(nodesUsed);
      for (const chunk of chunks) {
        packTriangles(chunk, triangles, chunk.triangleOffset);
        nodes.set(chunk.hierarchy.nodes, chunk.nodeOffset);
        resident.set(chunk, chunk.revision);
      }
      update(1, nodes);
      update(2, triangles);
      return;
    }
    for (const chunk of chunks) {
      if (resident.get(chunk) === chunk.revision) continue;
      if (scratch.length < chunk.data.length) scratch = new Float32Array(chunk.data.length);
      packTriangles(chunk, scratch, 0);
      write(1, chunk.nodeOffset, chunk.hierarchy.nodes);
      write(2, chunk.triangleOffset, scratch.subarray(0, chunk.data.length));
      resident.set(chunk, chunk.revision);
    }
  };
}
