// Exercise the staged observer as a late joiner to a native publisher.
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {join} from 'node:path';
import {pathToFileURL} from 'node:url';
import {gunzipSync} from 'node:zlib';

const [address, terrainId] = process.argv.slice(2);
const root = process.env.RUMOCA_LAB_SITE;
const moduleUrl = file => pathToFileURL(join(root, 'sim', file));
const {observeStreetClock} = await import(moduleUrl('street-clock.mjs'));
const {streetProgress} = await import(moduleUrl('generated/scene-projections.mjs'));
const catalog = JSON.parse(readFileSync(join(root, 'library/catalog.json')));
const {id, preview} = catalog.find(world => world.preview?.terrainId === terrainId);
const read = file => readFileSync(join(root, 'library/models', id, file));
const {activity} = JSON.parse(read(preview.tiles));
const {routes} = JSON.parse(activity.endsWith('.gz') ? gunzipSync(read(activity)) : read(activity));

const controller = new AbortController();
const canvas = {dataset:{}};
try {
  const arrived = Promise.withResolvers();
  const timer = setTimeout(() => arrived.reject(Error('No traffic snapshot')), 10000);
  timer.unref();
  const clock = observeStreetClock({
    address, terrainId, canvas, signal:controller.signal,
    warn:message => arrived.reject(Error(message)),
    redraw:() => { if (canvas.dataset.trafficStatus === 'live') arrived.resolve(); },
  });
  await arrived.promise;
  const {seconds, sunUp} = clock.sample();
  assert.equal(canvas.dataset.trafficGeneration, '1');
  assert.equal(canvas.dataset.trafficTick, '1');
  const states = routes.map(route => {
    const {speed, offset, points, activity, threshold} = route;
    const {station, active} = streetProgress({}, seconds, speed, offset, points.at(-1)[3],
      sunUp, ...activity, threshold);
    return [route.id, !!active, station];
  });
  process.stdout.write(JSON.stringify(states));
} finally {
  controller.abort();
}
