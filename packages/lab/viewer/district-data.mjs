import {sha256Hex} from './vendor/sha256.mjs';

export function resourceDigest(map, path) {
  if (!map.hashes) return;
  if (!Object.hasOwn(map.hashes, path)) throw Error('Missing terrain digest for '+path);
  return map.hashes[path];
}

// A static host can send .gz files either as stored bytes or as HTTP gzip.
export async function readPacked(url, signal, digest) {
  const response = await fetch(url, {signal});
  if (!response.ok) throw Error(`District resource ${url} returned ${response.status}`);
  let bytes = new Uint8Array(await response.arrayBuffer());
  if (bytes[0] === 0x1f && bytes[1] === 0x8b) {
    const raw = new Blob([bytes]).stream().pipeThrough(new DecompressionStream('gzip'));
    bytes = new Uint8Array(await new Response(raw).arrayBuffer());
  }
  if (digest !== undefined && await sha256Hex(bytes) !== digest) {
    throw Error('Terrain data mismatch for '+url);
  }
  signal?.throwIfAborted();
  return bytes;
}

// Retain verified input bytes across LOD changes. The worker owns the cache
// for the duration of one world. Mesh lifetime stays with the renderer.
export function recipeReader(capacity = 1024 * 1024) {
  const cache = new Map();
  let used = 0;
  return async (url, signal, digest) => {
    signal.throwIfAborted();
    if (!digest) return readPacked(url, signal);
    const resident = cache.get(digest);
    if (resident) {
      cache.delete(digest);
      cache.set(digest, resident);
      return resident;
    }
    const bytes = await readPacked(url, signal, digest);
    if (bytes.byteLength > capacity || cache.has(digest)) return bytes;
    while (used + bytes.byteLength > capacity) {
      const oldest = cache.keys().next().value;
      used -= cache.get(oldest).byteLength;
      cache.delete(oldest);
    }
    used += bytes.byteLength;
    cache.set(digest, bytes);
    return bytes;
  };
}

function floats(bytes) {
  const input = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  const values = new Float32Array(bytes.byteLength / 4);
  for (let i = 0; i < values.length; ++i) {
    values[i] = input.getFloat32(i * 4, true);
    if (!Number.isFinite(values[i])) throw Error('Invalid scenery contact');
  }
  return values;
}

export function unpackShore(bytes) {
  if (!bytes.byteLength || bytes.byteLength % 24) throw Error('Invalid water triangle length');
  return Float64Array.from(floats(bytes));
}

export async function districtShore(map, root, signal) {
  if (map.shore) {
    if (map.waterTriangles?.length) throw Error('Expected one shoreline layer');
    const bytes = await readPacked(new URL(map.shore, root), signal, resourceDigest(map, map.shore));
    return unpackShore(bytes);
  }
  if (map.waterTriangles?.length) {
    const points = new Float64Array(map.waterTriangles.length * 6);
    for (const [i, triangle] of map.waterTriangles.entries()) {
      if (triangle.length !== 3 || triangle.some(p => p.length !== 2 || !p.every(Number.isFinite))) {
        throw Error('Invalid water triangle');
      }
      points.set(triangle.flat(), i * 6);
    }
    return points;
  }
}

// Tile views stay in the renderer when the f64 copy transfers to the player.
export function unpackContacts(tiles, bytes) {
  const records = tiles.reduce((n,tile) => {
    const count = tile.boxCount ?? 0;
    if (!Number.isSafeInteger(count) || count < 0 || tile.obstacles) throw Error('Invalid scenery tile');
    return n + count;
  }, 0);
  if (bytes.byteLength !== records * 28) throw Error('Invalid scenery contact length');
  const values = floats(bytes);
  let offset = 0;
  for (const tile of tiles) {
    if (!tile.boxCount) continue;
    const end = offset + tile.boxCount * 7;
    tile.boxes = values.subarray(offset, end);
    offset = end;
  }
  return Float64Array.from(values);
}

export async function districtContacts(map, root, signal) {
  if (map.contacts) {
    const bytes = await readPacked(new URL(map.contacts, root), signal, resourceDigest(map, map.contacts));
    return unpackContacts(map.tiles, bytes);
  }
  const count = map.tiles.reduce((n,tile) => n + (tile.obstacles?.length ?? 0), 0);
  const solids = new Float64Array(7 * count);
  let offset = 0;
  for (const tile of map.tiles) {
    if (tile.boxCount) throw Error('Missing scenery contacts');
    for (const row of tile.obstacles ?? []) {
      if (row.length !== 7) throw Error('Invalid scenery box');
      solids.set(row, offset);
      offset += 7;
    }
  }
  return solids;
}
