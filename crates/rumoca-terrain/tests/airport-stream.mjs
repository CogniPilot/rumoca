// SPDX-License-Identifier: Apache-2.0
// Replay low and high flights through the installed scheduler. Disabling frustum
// culling lets us check every sector along the route without a GPU.
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFileSync} from 'node:fs';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {setImmediate as flush} from 'node:timers/promises';

const [site] = process.argv.slice(2);
if (!site) throw Error('Usage: node airport-stream.mjs <staged-web-root>');
const read = path => JSON.parse(readFileSync(join(site, 'library', path)));
const world = read('catalog.json').find(w => w.key === 'TapawingoSurvey');
const map = read(join('models', world.id, world.preview.tiles));
const {tiles, streaming} = map;
const {footprint, groundTrack, launchTiles, streamTiles} =
  await import(pathToFileURL(resolve(site, 'sim/world-tile-streaming.mjs')));
const point = name => world.spawnPoints.find(p => p.id === name).positionENU;
const [east, north] = point('park');
const [west, south] = point('airfield');
const steps = Math.ceil(Math.hypot(west - east, south - north) / 20);
const road = tile => tile.id.startsWith('roads-');
const surface = tile => tile.ground || (!tile.recipe && !road(tile));
const covers = (tile, x, z) => surface(tile) && footprint(tile, x, z).distance <= .01;
assert.equal(new Set(tiles.map(t => t.id)).size, tiles.length);
assert.ok(world.preview.layers.includes('aeroways.glb'));
assert.ok(!world.preview.layers.includes('PurdueAirport.glb'));
assert.ok(!world.preview.layers.includes('streets.glb'));

function launch(name) {
  const spawn = point(name);
  const initial = launchTiles(map, spawn, true);
  const ground = initial.filter(({tile, level}) => level === 'near' && covers(tile, spawn[0], -spawn[1]));
  assert.ok(ground.length, 'No ground on first frame at ' + name);
  if (name === 'airfield') assert.ok(ground.some(({tile}) => tile.ground && tile.recipe));
  return initial.map(({tile, level}) => ({tile, level, payload: {tile, level}}));
}
launch('airfield');

async function flight(high, reverse) {
  const initial = launch('park');
  const mounted = new Set(initial.map(m => m.payload));
  const pending = [], requests = [], track = groundTrack();
  const trace = createHash('sha256');
  const view = {high, visible: () => true};
  const stream = streamTiles(tiles, {
    ...streaming, initial,
    load(tile, level) {
      requests.push(tile.id);
      return new Promise(resolve => pending.push(() => resolve({tile, level})));
    },
    mount(mesh) { mounted.add(mesh); },
    release(mesh) { mounted.delete(mesh); },
  });
  let seconds = 0;
  async function sample(index) {
    const x = east + index / steps * (west - east);
    const z = -(north + index / steps * (south - north));
    const checkGround = () => assert.ok([...mounted].some(({tile, level}) =>
      level !== 'interior' && covers(tile, x, z)), 'Missing ground at ' + [index, x, z]);
    stream.update(x, z, x, z, track(x, z, seconds++), view);
    checkGround(); // The old mesh must survive while its replacement is in flight.
    await flush();
    if (reverse) pending.reverse();
    for (const finish of pending.splice(0)) finish();
    await flush();
    checkGround();
    trace.update(JSON.stringify([...mounted].map(m => m.tile.id + '/' + m.level).sort()));
  }
  async function settle(index) {
    for (let i = 0; i <= tiles.length; i++) {
      const before = requests.length;
      await sample(index);
      if (before === requests.length && !stream.stats().loading) {
        const active = [...mounted];
        const generated = active.filter(m => m.tile.recipe);
        assert.ok(generated.some(m => m.tile.ground && m.level === 'far'));
        assert.ok(generated.some(m => !m.tile.ground && m.level === 'far'));
        if (high) assert.ok(generated.every(m => m.level === 'far'));
        if (!high && index === middle) {
          assert.ok(generated.some(m => m.tile.ground && m.level === 'near'));
          assert.ok(generated.some(m => !m.tile.ground && m.level === 'near'));
        }
        if (index === steps) assert.ok(generated.some(m =>
          covers(m.tile, west, -south) && m.level === (high ? 'far' : 'near')));
        return new Set(active.map(m => m.tile.id));
      }
    }
    assert.fail('The stream never settled');
  }
  const middle = Math.floor(steps / 2);
  const park = await settle(0);
  for (let i = 1; i < steps; i++) await (i === middle ? settle(i) : sample(i));
  const airport = await settle(steps);
  for (let i = steps - 1; i > 0; i--) await (i === middle ? settle(i) : sample(i));
  const back = await settle(0);
  // Residency has hysteresis. Compare sectors that are clearly distinct at the endpoints.
  const restored = t => park.has(t.id) && !airport.has(t.id) && back.has(t.id);
  const remote = t => !park.has(t.id) && airport.has(t.id) && !back.has(t.id);
  assert.ok(tiles.some(t => road(t) && restored(t)));
  assert.ok(tiles.some(t => t.id.startsWith('roads-route-') && remote(t)));
  for (const ground of [true, false]) {
    const recipe = t => t.recipe && !!t.ground === ground;
    assert.ok(tiles.some(t => recipe(t) && restored(t)));
    assert.ok(tiles.some(t => recipe(t) && remote(t)));
  }
  stream.close();
  assert.equal(mounted.size, 0);
  return {requests, trace: trace.digest('hex')};
}

for (const high of [false, true]) {
  const result = await flight(high, false);
  assert.deepEqual(await flight(high, true), result);
  console.log(high ? 'High' : 'Low', 'flight,', result.requests.length,
    'requests. Continuous ground and identical residency out and back in both load orders.');
}
