// Compare the core against its untiled street export. Outlying sectors only
// exist in tiled form, so verify their cell ownership and attributes directly.
import assert from 'node:assert/strict';
import {hash} from 'node:crypto';
import {existsSync, readFileSync} from 'node:fs';
import {dirname, join} from 'node:path';
import {gzipSync} from 'node:zlib';

const [original, manifest] = process.argv.slice(2);
if (!original || !manifest || process.argv.length !== 4) {
  throw Error('Usage: node street-parity.mjs <streets.glb> <street-tiles.json>');
}

function decode(bytes) {
  assert.equal(bytes.toString('ascii', 0, 4), 'glTF');
  assert.equal(bytes.readUInt32LE(4), 2);
  assert.equal(bytes.readUInt32LE(8), bytes.length);
  assert.equal(bytes.toString('ascii', 16, 20), 'JSON');
  const end = 20 + bytes.readUInt32LE(12);
  const doc = JSON.parse(bytes.subarray(20, end));
  assert.equal(bytes.toString('ascii', end + 4, end + 8), 'BIN\0');
  const bin = bytes.subarray(end + 8);
  assert.equal(bytes.readUInt32LE(end), bin.length);
  assert.deepEqual(doc.buffers, [{byteLength: bin.length}]);
  // A transform or an unreferenced mesh would invalidate world-space comparisons.
  assert.deepEqual(doc.scenes[doc.scene].nodes, [0]);
  assert.deepEqual(doc.nodes.map(({name, ...node}) => node), [{mesh: 0}]);
  assert.equal(doc.meshes.length, 1);
  return {doc, bin, parts: doc.meshes[0].primitives};
}

function accessor({doc, bin}, id, component, type, size) {
  const attr = doc.accessors[id];
  assert.equal(attr.componentType, component);
  assert.equal(attr.type, type);
  assert.equal(attr.normalized ?? false, component === 5121);
  assert(!attr.sparse && Number.isInteger(attr.count) && attr.count > 0);
  const view = doc.bufferViews[attr.bufferView];
  assert.equal(view.buffer, 0);
  const base = view.byteOffset ?? 0;
  const start = attr.byteOffset ?? 0;
  const stride = view.byteStride ?? size;
  assert(base >= 0 && start >= 0 && stride >= size);
  assert(base + view.byteLength <= bin.length);
  assert(start + (attr.count - 1) * stride + size <= view.byteLength);
  return {start: base + start, stride, size, attr};
}

const layout = {
  POSITION: [5126, 'VEC3', 12],
  NORMAL: [5126, 'VEC3', 12],
  COLOR_0: [5121, 'VEC4', 4],
  TEXCOORD_0: [5126, 'VEC2', 8],
  TANGENT: [5126, 'VEC4', 16],
};

function attributes(glb, part) {
  const keys = Object.keys(layout).slice(0, part.attributes.TEXCOORD_0 === undefined ? 3 : 5);
  assert.deepEqual(Object.keys(part.attributes).sort(), [...keys].sort());
  const fields = keys.map(key => accessor(glb, part.attributes[key], ...layout[key]));
  for (const field of fields) assert.equal(field.attr.count, fields[0].attr.count);
  return fields;
}

// Keep just 32 bytes per face. Sorting offsets keeps duplicates and avoids
// retaining millions of individual strings, buffers or expanded vertices.
function digest(faces) {
  const offsets = new Uint32Array(faces.length / 32);
  for (let i = 0; i < offsets.length; i++) offsets[i] = i * 32;
  offsets.sort((a, b) => faces.readUInt32BE(a) - faces.readUInt32BE(b)
    || faces.compare(faces, b, b + 32, a, a + 32));
  const sorted = Buffer.allocUnsafe(faces.length);
  for (const [i, offset] of offsets.entries()) faces.copy(sorted, i * 32, offset, offset + 32);
  return hash('sha256', sorted);
}

function triangles(glb, part, batch, cell) {
  const {doc, bin} = glb;
  assert.equal(part.mode ?? 4, 4);
  const component = doc.accessors[part.indices].componentType;
  assert([5123, 5125].includes(component));
  const indices = accessor(glb, part.indices, component, 'SCALAR', component === 5123 ? 2 : 4);
  const restart = component === 5123 ? 0xffff : 0xffffffff;
  const fields = attributes(glb, part);
  const position = fields[0].attr;
  const triangle = Buffer.allocUnsafe(3 * fields.reduce((sum, f) => sum + f.size, 0));
  assert.equal(indices.attr.count % 3, 0);
  if (batch) assert(batch.used + indices.attr.count / 3 <= batch.faces.length / 32, 'Extra triangles');
  const min = [Infinity, Infinity, Infinity], max = min.map(x => -x);
  let offset = 0, east = 0, south = 0;
  for (let i = 0; i < indices.attr.count; i++) {
    const vertex = bin.readUIntLE(indices.start + i * indices.stride, indices.size);
    assert(vertex < position.count && vertex !== restart, 'Invalid street vertex index');
    const point = offset;
    for (const field of fields) {
      const from = field.start + vertex * field.stride;
      offset += bin.copy(triangle, offset, from, from + field.size);
    }
    for (let axis = 0; axis < 3; axis++) {
      const value = triangle.readFloatLE(point + axis * 4);
      assert(Number.isFinite(value), 'Nonfinite street vertex');
      if (axis === 0) east += value;
      if (axis === 2) south += value;
      min[axis] = Math.min(min[axis], value);
      max[axis] = Math.max(max[axis], value);
    }
    // Preserve winding and the association of each attribute with its corner.
    if (offset === triangle.length) {
      if (cell) {
        // RoadSurvey.District assigns the whole triangle by its centroid.
        assert.equal(Math.floor(east / (3 * 640) + 0.5), cell.x, 'Wrong street column');
        assert.equal(Math.floor(south / (3 * 640) + 0.5), cell.z, 'Wrong street row');
      }
      if (batch) hash('sha256', triangle, 'buffer').copy(batch.faces, 32 * batch.used++);
      offset = east = south = 0;
    }
  }
  assert.deepEqual(position.min, min);
  assert.deepEqual(position.max, max);
  return {min, max};
}

const sharedMaps = new Map();

function materialMaps({doc, bin}, part) {
  const material = doc.materials[part.material];
  const pbr = material.pbrMetallicRoughness;
  return [pbr.baseColorTexture, material.normalTexture, pbr.metallicRoughnessTexture].map(slot => {
    if (!slot) return null;
    const image = doc.images[doc.textures[slot.index].source];
    if (image.uri) {
      assert.match(image.uri, /^road-[a-f0-9]{64}\.png$/);
      const bytes = readFileSync(join(dirname(manifest), image.uri));
      const digest = hash('sha256', bytes);
      assert.equal(image.uri, 'road-' + digest + '.png');
      sharedMaps.set(image.uri, bytes.length);
      return digest;
    }
    const view = doc.bufferViews[image.bufferView];
    const offset = view.byteOffset ?? 0;
    return hash('sha256', bin.subarray(offset, offset + view.byteLength));
  });
}

function reference(bytes) {
  const compressed = gzipSync(bytes).length;
  const glb = decode(bytes);
  const batches = new Map();
  for (const part of glb.parts) {
    const name = glb.doc.materials[part.material].name;
    assert(name && !batches.has(name), 'Expected one original primitive per material');
    const count = glb.doc.accessors[part.indices].count / 3;
    const batch = {faces: Buffer.allocUnsafe(32 * count), used: 0, maps: materialMaps(glb, part)};
    triangles(glb, part, batch);
    batch.expected = digest(batch.faces);
    batch.used = 0;
    batches.set(name, batch);
  }
  return {compressed, batches};
}

function checkTile(tile, batches) {
  const id = /^roads-(route-)?(-?\d+)-(-?\d+)\.glb$/.exec(tile.id);
  assert(id, 'Invalid street sector ID');
  const route = !!id[1];
  const cell = {x: Number(id[2]), z: Number(id[3])};
  assert.equal(tile.near, tile.id);
  assert.equal(tile.far, tile.id);
  const bytes = readFileSync(join(dirname(manifest), tile.id));
  assert.equal(hash('sha256', bytes), tile.sha256, tile.id);
  const glb = decode(bytes);
  assert(glb.parts.length, tile.id);
  const bounds = glb.parts.map(part => {
    const name = glb.doc.materials[part.material].name;
    assert(batches.has(name), `Unexpected material ${name} in ${tile.id}`);
    const batch = batches.get(name);
    assert.deepEqual(materialMaps(glb, part), batch.maps, name + ' PBR maps');
    return triangles(glb, part, route ? null : batch, cell);
  });
  for (const [i, axis] of ['X', 'Y', 'Z'].entries()) {
    assert.equal(tile['min' + axis], Math.min(...bounds.map(b => b.min[i])), tile.id);
    assert.equal(tile['max' + axis], Math.max(...bounds.map(b => b.max[i])), tile.id);
  }
  const count = glb.parts.reduce((n, part) => n + glb.doc.accessors[part.indices].count / 3, 0);
  return {route, count, bytes: gzipSync(bytes).length};
}

const index = readFileSync(manifest);
const tiles = JSON.parse(index);
assert(Array.isArray(tiles) && tiles.length, 'Expected at least one street tile');
assert.equal(new Set(tiles.map(t => t.id)).size, tiles.length, 'Duplicate street tile');
const {compressed, batches} = reference(readFileSync(original));
const sizes = tiles.map(tile => {
  try {
    return checkTile(tile, batches);
  } catch (cause) {
    throw Error(`Failed to verify ${tile.id}`, {cause});
  }
});
let total = 0;
for (const [name, batch] of batches) {
  assert.equal(batch.used, batch.faces.length / 32, name + ' triangle count');
  assert.equal(digest(batch.faces), batch.expected, name + ' triangle data');
  total += batch.used;
  console.log(name, batch.used, 'matching triangles');
}
const core = sizes.filter(s => !s.route);
const route = sizes.filter(s => s.route);
if (existsSync(join(dirname(manifest), 'extent.bin'))) assert(route.length, 'Missing regional streets');
console.log(`${core.length} core sectors, ${total} matching triangles.`);
if (route.length) {
  const count = route.reduce((n, s) => n + s.count, 0);
  console.log(`${route.length} regional sectors, ${count} triangles checked independently.`);
}
const sum = rows => rows.reduce((n, s) => n + s.bytes, 0);
const maps = [...sharedMaps.values()].reduce((a, b) => a + b, 0);
console.log('All cell assignments, PBR maps, bounds and tile hashes verified.');
console.log(`Gzip bytes for original ${compressed}, core ${sum(core)}, regional ${sum(route)}, shared maps ${maps}, manifest ${gzipSync(index).length}.`);
