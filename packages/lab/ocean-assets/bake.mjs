import * as T from 'three';
import {GLTFExporter} from './exporters/GLTFExporter.js';
import {mergeGeometries,mergeVertices} from './utils/BufferGeometryUtils.js';
import {MeshoptSimplifier} from './simplifier.mjs';

const basis = new T.Matrix4().makeRotationX(-Math.PI / 2);

function textureFor(texture, cache) {
  if (!texture || !texture.image?.data) return texture;
  if (cache.has(texture)) return cache.get(texture);
  const {data,width,height} = texture.image;
  if (!(data instanceof Uint8Array) || data.length !== width * height * 4) return null;
  const canvas = new OffscreenCanvas(width, height);
  canvas.getContext('2d').putImageData(new ImageData(new Uint8ClampedArray(data),width,height),0,0);
  const image = new T.CanvasTexture(canvas).copy(texture);
  image.source = new T.Source(canvas);
  cache.set(texture,image);
  return image;
}

function materialFor(source, cache) {
  if (cache.has(source)) return cache.get(source);
  const properties = {
    name: source.name, color: source.color, map: textureFor(source.map,cache),
    opacity: source.opacity, transparent: source.transparent, alphaTest: source.alphaTest,
    side: source.side === T.BackSide ? T.FrontSide : source.side, vertexColors: true,
  };
  const material = source.isMeshBasicMaterial ? new T.MeshBasicMaterial(properties) : new T.MeshStandardMaterial({
    ...properties, roughness: source.roughness ?? 0.85, metalness: source.metalness ?? 0,
    normalMap: textureFor(source.normalMap,cache), roughnessMap: textureFor(source.roughnessMap,cache),
    metalnessMap: textureFor(source.metalnessMap,cache), emissive: source.emissive,
    normalScale: source.normalScale, emissiveIntensity: source.emissiveIntensity ?? 1,
  });
  cache.set(source, material);
  return material;
}

function transformedPrimitive(data, matrix, shade, reverse) {
  const geometry = data.clone().applyMatrix4(matrix);
  const position = geometry.getAttribute('position');
  const color = geometry.getAttribute('color');
  const uv = geometry.getAttribute('uv');
  const vertices = new Uint8Array(position.count * 4);
  for (let i = 0; i < position.count; i++) {
    vertices[4 * i] = Math.round(255 * Math.min(1, shade.r * (color?.getX(i) ?? 1)));
    vertices[4 * i + 1] = Math.round(255 * Math.min(1, shade.g * (color?.getY(i) ?? 1)));
    vertices[4 * i + 2] = Math.round(255 * Math.min(1, shade.b * (color?.getZ(i) ?? 1)));
    vertices[4 * i + 3] = color?.itemSize === 4 ? Math.round(255 * color.getW(i)) : 255;
  }
  geometry.setAttribute('color', new T.BufferAttribute(vertices, 4, true));
  if (!geometry.getAttribute('normal')) geometry.computeVertexNormals();
  if (!uv) geometry.setAttribute('uv', new T.BufferAttribute(new Float32Array(position.count * 2), 2));
  if (reverse) {
    const values = geometry.index.array;
    for (let i = 0; i < values.length; i += 3) {
      const second = values[i + 1];
      values[i + 1] = values[i + 2];
      values[i + 2] = second;
    }
  }
  return geometry;
}

function compactGeometry(geometry, simplified) {
  const [remap, length] = MeshoptSimplifier.compactMesh(simplified);
  for (const [name, attribute] of Object.entries(geometry.attributes)) {
    const values = new attribute.array.constructor(length * attribute.itemSize);
    for (let i = 0; i < remap.length; i++) {
      if (remap[i] >= length) continue;
      const offset = i * attribute.itemSize;
      values.set(attribute.array.subarray(offset,offset+attribute.itemSize),remap[i]*attribute.itemSize);
    }
    geometry.setAttribute(name,new T.BufferAttribute(values,attribute.itemSize,attribute.normalized));
  }
  geometry.setIndex(new T.BufferAttribute(simplified,1));
}

function simplifyRubble(original, name) {
  if (!['Fractured granite','Beach pebbles and reef rubble'].includes(name)) return original;
  const geometry = new T.BufferGeometry();
  const position = original.getAttribute('position');
  const welded = new Map(), indices = [];
  const points = [], uvs = [];
  for (const vertex of original.index.array) {
    const p = [position.getX(vertex),position.getY(vertex),position.getZ(vertex)];
    const key = p.map(value=>Math.round(value*100000)).join(',');
    if(!welded.has(key)){
      welded.set(key,welded.size);
      points.push(...p);
      uvs.push(p[0]+.35*p[2],p[1]+.35*p[2]);
    }
    indices.push(welded.get(key));
  }
  const positions=Float32Array.from(points);
  const target=Math.max(18,Math.floor(indices.length*.22/3)*3);
  const [simplified]=MeshoptSimplifier.simplify(Uint32Array.from(indices),positions,3,target,.095);
  if(simplified.length>=indices.length||simplified.length<12)return original;
  geometry.setAttribute('position',new T.BufferAttribute(positions,3));
  geometry.setAttribute('uv',new T.Float32BufferAttribute(uvs,2));
  compactGeometry(geometry,simplified);
  geometry.computeVertexNormals();
  return geometry;
}

// Compact indexed groups before applying instance transforms so each piece only
// copies the vertices belonging to its material and draw range.
function primitive(mesh, start, count, material) {
  const source = mesh.geometry;
  const size = source.index?.count ?? source.getAttribute('position').count;
  const first = Math.max(start, source.drawRange.start);
  const end = Math.min(size, start + count, source.drawRange.start + source.drawRange.count);
  if (first + 2 >= end) return;
  const geometry = new T.BufferGeometry();
  const original = new Map(), indices = [];
  for (let i = first; i < end - (end - first) % 3; i++) {
    const vertex = source.index?.getX(i) ?? i;
    if (!original.has(vertex)) original.set(vertex, original.size);
    indices.push(original.get(vertex));
  }
  const pose = mesh.isSkinnedMesh || mesh.morphTargetInfluences?.some(Boolean);
  const point = new T.Vector3();
  for (const name of ['position','normal','uv','color']) {
    if (name === 'color' && !material.vertexColors) continue;
    const attribute = source.getAttribute(name);
    if (!attribute) continue;
    const points = new Float32Array(original.size * attribute.itemSize);
    for (const [vertex, output] of original) {
      if (pose && name === 'position') {
        mesh.getVertexPosition(vertex, point).toArray(points, output * 3);
        continue;
      }
      for (let k = 0; k < attribute.itemSize; k++) {
        points[output * attribute.itemSize + k] = attribute.getComponent(vertex, k);
      }
    }
    geometry.setAttribute(name, new T.BufferAttribute(points, attribute.itemSize));
  }
  geometry.setIndex(indices);
  if (pose) geometry.computeVertexNormals();
  return mergeVertices(geometry,0.00001);
}

function appendMesh(mesh, basis, buckets, cache, samplePose) {
  if (!mesh.isMesh || !mesh.geometry.getAttribute('position')) return;
  if (!samplePose && (mesh.isSkinnedMesh || mesh.morphTargetInfluences?.some(Boolean))) return;
  const materials = Array.isArray(mesh.material) ? mesh.material : [mesh.material];
  const groups = materials.length === 1 ? [{materialIndex: 0, start: 0, count: Infinity}] : mesh.geometry.groups;
  const matrix = new T.Matrix4(), instance = new T.Matrix4();
  const white = new T.Color(1, 1, 1), shade = new T.Color();
  const shadows=mesh.castShadow&&mesh.name!=='Beach pebbles and reef rubble';
  for (const {materialIndex, start, count} of groups) {
    const source = materials[materialIndex];
    if (!source?.visible || source.isShaderMaterial) continue;
    const primitiveGeometry = primitive(mesh, start, count, source);
    if (!primitiveGeometry) continue;
    const data = mesh.isInstancedMesh ? simplifyRubble(primitiveGeometry,mesh.name) : primitiveGeometry;
    const material = materialFor(source, cache);
    for (let i = 0; i < (mesh.isInstancedMesh ? mesh.count : 1); i++) {
      matrix.multiplyMatrices(basis, mesh.matrixWorld);
      if (mesh.isInstancedMesh) {
        mesh.getMatrixAt(i, instance);
        matrix.multiply(instance);
      }
      if (mesh.instanceColor) mesh.getColorAt(i, shade);
      else shade.copy(white);
      const reverse = (matrix.determinant() < 0) !== (source.side === T.BackSide);
      const transformed = transformedPrimitive(data, matrix, shade, reverse);
      const key = material.id + ':' + Math.floor(matrix.elements[12] / 24) + ':' + Math.floor(matrix.elements[14] / 24)+':'+Number(shadows);
      if (!buckets.has(key)) buckets.set(key, {material, shadows, pieces: []});
      buckets.get(key).pieces.push(transformed);
    }
  }
}

// STL imports duplicate the vertices of every facet. Weld the pose before
// reducing it, leaving the original animated rig and its normals untouched.
function compactPose(source, material) {
  if (!material.map) source.deleteAttribute('uv');
  source.deleteAttribute('normal');
  const geometry = mergeVertices(source, 0.00002);
  const positions = geometry.getAttribute('position').array;
  const target = Math.max(120, Math.floor(geometry.index.count / 45) * 3);
  const [indices] = MeshoptSimplifier.simplify(
    Uint32Array.from(geometry.index.array), positions, 3, target, 0.0025
  );
  compactGeometry(geometry, indices);
  geometry.computeVertexNormals();
  return geometry;
}

function bakedScene(roots, origin, samplePose) {
  const scene = new T.Scene(), buckets = new Map(), cache = new Map();
  const frame = basis.clone();
  if (origin) {
    origin.updateWorldMatrix(true, false);
    frame.multiply(origin.matrixWorld.clone().invert());
  }
  for (const root of roots) {
    if (!root) continue;
    root.updateWorldMatrix(true, true);
    root.traverseVisible(mesh => appendMesh(mesh, frame, buckets, cache, samplePose));
  }
  for (const {material, shadows, pieces} of buckets.values()) {
    const combined = mergeGeometries(pieces);
    if (!combined) throw Error('Inconsistent baked attributes for ' + material.name);
    const geometry = samplePose && combined.index.count > 9000
      ? compactPose(combined, material) : mergeVertices(combined,0.00001);
    const mesh=new T.Mesh(geometry, material);
    mesh.name=shadows?'Harbor surface':'Harbor surface without shadow';
    scene.add(mesh);
  }
  scene.name = origin?.name ?? 'Ocean';
  return scene;
}

export async function sceneGlb(sources, maxTextureSize = 1024) {
  await MeshoptSimplifier.ready;
  const scenes = sources.map(({roots,origin,samplePose})=>bakedScene(roots,origin,samplePose));
  const meshes = scenes.flatMap(scene=>scene.children);
  const bytes = await new GLTFExporter().parseAsync(scenes, {binary: true, maxTextureSize});
  return {bytes, meshes: meshes.length, triangles: meshes.reduce((total,mesh)=>total+mesh.geometry.index.count/3,0)};
}
