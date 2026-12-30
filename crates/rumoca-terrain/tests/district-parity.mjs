// SPDX-License-Identifier: Apache-2.0
// Compare a native Tapawingo preview to wasm-bindgen --target web output.
import assert from 'node:assert/strict';
import {readFileSync, statSync} from 'node:fs';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {gunzipSync, gzipSync} from 'node:zlib';

const [site, runtime, option] = process.argv.slice(2);
const measure = option === '--measure';
if (!site || !runtime || process.argv.length !== (measure ? 5 : 4)) {
  throw new Error('Usage: node district-parity.mjs <native-site-dir> <wasm-bindgen-dir> [--measure]');
}

const read = name => readFileSync(join(site, name));
const textures = new Map();
const {tiles} = JSON.parse(read('corridor.json'));
const patches = tiles.filter(t => t.ground);
assert.ok(patches.length && patches.length < tiles.length, 'Expected ground and building recipes');
assert.equal(new Set(tiles.map(t => t.id)).size, tiles.length);
const {CityBuilder, default: init} = await import(pathToFileURL(resolve(runtime, 'city_builder.js')));
const wasm = readFileSync(join(runtime, 'city_builder_bg.wasm'));
await init({module_or_path: wasm});

function compare(name, generated) {
  const native = read(name);
  if (!native.equals(generated)) {
    const index = native.findIndex((byte, i) => byte !== generated[i]);
    throw new Error(`${name} differs at byte ${index < 0 ? native.length : index} (native ${native.length}, WASM ${generated.length})`);
  }
  return native;
}

// Check the actual triangles across all material batches. An intact bounding
// box alone would not catch a missing patch of grass or paving.
function groundArea(doc, bin, part) {
  const position = doc.accessors[part.attributes.POSITION];
  const vertices = doc.bufferViews[position.bufferView];
  const base = (vertices.byteOffset ?? 0) + (position.byteOffset ?? 0);
  const indices = doc.accessors[part.indices];
  const start = (doc.bufferViews[indices.bufferView].byteOffset ?? 0) + (indices.byteOffset ?? 0);
  assert.ok([5123, 5125].includes(indices.componentType));
  const size = indices.componentType === 5123 ? 2 : 4;
  const point = k => base + bin.readUIntLE(start + k * size, size) * (vertices.byteStride ?? 12);
  let area = 0;
  for (let i = 0; i < indices.count; i += 3) {
    const a = point(i), b = point(i + 1), c = point(i + 2);
    const x = bin.readFloatLE(a), z = bin.readFloatLE(a + 8);
    area += (bin.readFloatLE(b + 8) - z) * (bin.readFloatLE(c) - x)
          - (bin.readFloatLE(c + 8) - z) * (bin.readFloatLE(b) - x);
  }
  return area / 2;
}

function inspect(tile, native) {
  assert.equal(native.toString('ascii', 0, 4), 'glTF', tile.id);
  assert.equal(native.readUInt32LE(8), native.length, tile.id);
  const end = 20 + native.readUInt32LE(12);
  const doc = JSON.parse(native.subarray(20, end));
  const parts = doc.meshes.flatMap(mesh => mesh.primitives);
  const buffers = new Set(parts.map(p => p.attributes.POSITION));
  const count = [...buffers].reduce((n, i) => n + doc.accessors[i].count, 0);
  assert.ok(count > 0, tile.id);
  if (tile.ground) {
    const expected = (tile.maxX - tile.minX) * (tile.maxZ - tile.minZ);
    const bin = native.subarray(end + 8);
    const area = parts.reduce((n, p) => n + groundArea(doc, bin, p), 0);
    assert.ok(expected > 0 && Math.abs(area / expected - 1) < 1e-5, tile.id + ' surface coverage');
    for (const {uri} of doc.images) {
      if (!textures.has(uri)) textures.set(uri, statSync(join(site, uri)).size);
    }
  }
  return count;
}

const weights = read('district-model.json');
const builder = new CityBuilder(weights);
const times = {near: [], far: []};
const compressed = {near: 0, far: 0};
let recipeBytes = 0;
let buildings = 0, vertices = 0;
try {
  for (const tile of tiles) {
    const packed = read(tile.recipe);
    recipeBytes += packed.length;
    const recipe = gunzipSync(packed);
    const data = JSON.parse(recipe);
    if (tile.ground) {
      assert.equal(data.heights.length, 33 * 33);
      assert.equal(data.cover.length, 129 * 129);
      assert.equal(Math.fround(data.west), Math.fround(tile.minX));
      assert.equal(Math.fround(data.south), Math.fround(tile.minZ));
    } else {
      assert.ok(Array.isArray(data) && data.length > 0, tile.id);
      buildings += data.length;
    }
    const counts = {};
    for (const level of ['near', 'far']) {
      const start = performance.now();
      const mesh = builder.generate(recipe, level === 'near');
      if (measure) {
        times[level].push(performance.now() - start);
        compressed[level] += gzipSync(mesh).length;
      }
      counts[level] = inspect(tile, compare(tile[level], mesh));
      vertices += counts[level];
    }
    if (tile.ground) assert.ok(counts.near > counts.far, tile.id + ' ground refinement');
  }
  // The same worker may revisit a district after processing unrelated terrain.
  // Repeat against the same native references in the opposite tile and LOD order.
  for (const tile of [...tiles].reverse()) {
    const recipe = gunzipSync(read(tile.recipe));
    for (const level of ['far', 'near']) compare(tile[level], builder.generate(recipe, level === 'near'));
  }
} finally {
  builder.free();
}
console.log(`${patches.length} ground patches, ${tiles.length - patches.length} districts, ${buildings} buildings, ${vertices} vertices. All ${2 * tiles.length} GLBs match byte for byte in both orders.`);
if (measure) {
  // Each file can be requested independently. Count common assets once.
  const maps = [...textures.values()].reduce((sum, n) => sum + n, 0);
  const common = recipeBytes + weights.length + readFileSync(join(runtime, 'city_builder.js')).length;
  const published = common + gzipSync(wasm, {level: 9}).length;
  console.log(`Recipes ${recipeBytes} bytes. With weights ${recipeBytes + weights.length} bytes.`);
  console.log(`With weights and browser generator ${common + wasm.length} bytes staged, ${published} bytes with precompressed WASM.`);
  console.log(`Both paths also share ${maps} bytes of ground textures.`);
  for (const level of ['near', 'far']) {
    const samples = times[level].sort((a, b) => a - b);
    const ms = fraction => samples[Math.ceil(samples.length * fraction) - 1].toFixed(2);
    console.log(`${level} GLBs ${compressed[level]} bytes with gzip. WASM generation p50 ${ms(0.5)} ms, p95 ${ms(0.95)} ms per tile.`);
  }
}
