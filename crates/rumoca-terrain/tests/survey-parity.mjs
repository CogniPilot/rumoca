// Compare the native and web exports produced together by "cargo terrain lab".
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {existsSync, readFileSync} from 'node:fs';
import {join} from 'node:path';
import {gunzipSync} from 'node:zlib';
import {districtShore, unpackContacts, unpackShore} from '../../../packages/lab/viewer/district-data.mjs';

const [checkout, site] = process.argv.slice(2);
if (!checkout || !site || process.argv.length !== 4) {
  throw Error('Usage: node survey-parity.mjs <lab-source-root> <staged-web-root>');
}

const sha = bytes => createHash('sha256').update(bytes).digest('hex');
const worlds = JSON.parse(readFileSync(join(site, 'library/catalog.json')));
const surveys = worlds.filter(world => world.preview?.terrainId);
assert.ok(surveys.length, 'No surveys with a terrain ID in this catalog');
for (const {key, id, preview, ambience} of surveys) {
  const native = join(checkout, 'modelica/packs/RumPakCities/Worlds', key, 'Resources/Visualization');
  const web = join(site, 'library/models', id);
  const index = readFileSync(join(web, preview.tiles));
  assert.equal(sha(index), preview.terrainId, key);
  const map = JSON.parse(index);
  const nativeIndex = readFileSync(join(native, preview.tiles));
  const original = JSON.parse(nativeIndex);
  const metadata = JSON.parse(readFileSync(join(native, '../../model.json')));
  assert.ok(ambience?.side > 1, key + ' ambience grid');
  assert.deepEqual(metadata.ambience, ambience, key + ' ambient layers');
  for (const layer of ['ground', 'urban']) {
    assert.equal(ambience[layer].length, ambience.side ** 2, key + ' ' + layer);
  }
  for (const cue of ['outdoor', 'city', 'wind', 'crickets', 'gale']) {
    const file = ambience[cue].split('/').pop();
    assert.match(file, /\.opus$/);
    assert.ok(existsSync(join(site, 'library/audio/Effects', file)), key + ' ' + file);
  }
  assert.deepEqual(metadata.preview.shadows, preview.shadows, key + ' sun shadow coverage');
  if (metadata.preview.terrainId) {
    assert.equal(metadata.preview.terrainId, preview.terrainId, key);
    assert.ok(nativeIndex.equals(index), key + ' tile index');
  }
  assert.equal(map.model, original.model, key);
  assert.deepEqual(map.tiles.map(t => t.id), original.tiles.map(t => t.id), key);
  const terrain = readFileSync(join(native, '../../TerrainData.mo'));
  assert.equal(map.terrainDataSha256, sha(terrain), key + ' elevation and deck model');
  assert.deepEqual(map.shelters, original.shelters, key);
  const unpack = (name, root = web) => {
    const path = join(root, name);
    // The library loader always fetches the compressed mesh. An old unpacked
    // export can coexist on disk after reinstalling a survey.
    const packed = root === web && name.endsWith('.glb') ||
      !existsSync(path) && /\.(wasm|glb)$/.test(name);
    const file = packed ? path + '.gz' : path;
    const stored = readFileSync(file);
    const data = file.endsWith('.gz') ? gunzipSync(stored) : stored;
    const hashes = root === web ? map.hashes : original.hashes;
    assert.equal(sha(data), hashes?.[name], join(root, name));
    return data;
  };
  const compareInput = name => {
    assert.ok(unpack(name).equals(unpack(name, native)), name);
  };
  assert.deepEqual(map.layers, preview.layers, key + ' web layers');
  assert.deepEqual(map.layers, metadata.preview.layers, key + ' native layers');
  for (const layer of map.layers) compareInput(layer);
  if (map.model) {
    unpack('city_builder_bg.wasm');
    compareInput(map.model);
  }
  if (preview.activity) {
    if (original.activity) compareInput(map.activity);
    const activity = unpack(map.activity);
    assert.ok(activity.equals(readFileSync(join(native, preview.activity))));
    const {routes} = JSON.parse(activity);
    const actors = [];
    if (routes.some(r => r.walk)) {
      actors.push('Person.glb');
      const person = readFileSync(join(checkout, 'modelica/packs/RumPakStd/Entities/Actor/Resources/Visualization/Momentum/Person.glb'));
      const staged = gunzipSync(readFileSync(join(site, 'library/models/Entities.Actor.Walker/Momentum/Person.glb.gz')));
      assert.ok(person.equals(staged), key + ' Walker');
      assert.equal(sha(staged), map.hashes['Person.glb'], key + ' pedestrian model');
    }
    if (routes.some(r => !r.walk)) {
      actors.push('vehicle.glb');
      compareInput('vehicle.glb');
    }
    assert.deepEqual(map.actors, actors, key + ' activity models');
  }
  const shore = map.shore ? unpackShore(unpack(map.shore)) : await districtShore(map);
  const nativeShore = original.shore ? unpackShore(unpack(original.shore, native))
    : await districtShore(original);
  assert.deepEqual(shore, nativeShore, key + ' shoreline');
  const boxes = unpackContacts(map.tiles, map.contacts ? unpack(map.contacts) : new Uint8Array());
  const nativeBoxes = original.contacts && unpackContacts(original.tiles, unpack(original.contacts, native));
  if (nativeBoxes) assert.deepEqual(boxes, nativeBoxes, key + ' boxes');
  let offset = 0;
  for (const [i,tile] of map.tiles.entries()) {
    const source = original.tiles[i];
    assert.equal(tile.recipe, source.recipe, tile.id);
    if (source.recipe) {
      compareInput(source.recipe);
    }
    for (const name of new Set([tile.near, tile.far, tile.interior])) {
      if (name && map.hashes?.[name]) compareInput(name);
    }
    if (nativeBoxes) {
      assert.equal(tile.boxCount ?? 0, source.boxCount ?? 0, tile.id);
      offset += (tile.boxCount ?? 0) * 7;
      continue;
    }
    const records = source.obstacles ?? [];
    assert.equal(tile.boxCount ?? 0, records.length, tile.id);
    for (const row of records) {
      for (const value of row) assert.equal(boxes[offset++], value, tile.id);
    }
  }
  assert.equal(offset, boxes.length);
  console.log(key, map.tiles.length, 'tiles,', offset / 7, 'matching contacts,',
    (shore?.length ?? 0) / 6, 'water triangles');
}
