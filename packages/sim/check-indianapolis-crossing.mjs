import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {resolve} from 'node:path';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {loadFmuIndex, openFmuSession} from './viewer/fmu-session.mjs';
import {bindPlacedObstacles} from './viewer/spawned-models.mjs';
import {districtObstacles} from './viewer/worlds/city/districts.mjs';

const [runtimePath, mapPath] = process.argv.slice(2);
if (!runtimePath || !mapPath) {
  throw new Error('Usage: node packages/sim/check-indianapolis-crossing.mjs RUNTIME_BUILD DISTRICTS_JSON');
}
const base = pathToFileURL(resolve(runtimePath) + '/');
const fetchFile = async url => new Response(await readFile(fileURLToPath(url)));
const entry = JSON.parse(await readFile(new URL('manifest.json', base)));
const index = await loadFmuIndex(new URL(entry.index, base).href, entry.sha256, {fetch: fetchFile});
const map = JSON.parse(await readFile(mapPath));

async function drive(start, axis, crossing, finish) {
  const direction = Math.sign(finish - crossing);
  const spawn = typeof start === 'string' ? map.spawns.find(row => row.id === start) : start;
  assert.ok(spawn, 'The crossing has a starting point');
  const {id} = spawn;
  const parameters = {
    'system.initialState[1]': spawn.east,
    'system.initialState[2]': spawn.north,
    'system.initialState[3]': spawn.heading,
    'system.initialState[7]': spawn.up,
  };
  const run = await openFmuSession({index, base, parameters, fetch: fetchFile, instanceName: id});
  try {
    const input = run.bind_inputs(JSON.stringify(['drive', 'brake', 'steering']));
    const output = run.bind_outputs(JSON.stringify(['chassisENU[1]', 'chassisENU[2]', 'chassisENU[3]']));
    const placement = bindPlacedObstacles(run, index);
    assert.ok(placement, 'the runtime accepts the same scenery obstacles as the browser');
    const step = .02;
    let position = run.read_bound(output);
    assert.ok(Math.abs(position[axis] - [spawn.east, spawn.north][axis]) < .2, 'starts on the chosen route');
    let overCrossing;
    run.write_bound(input, Float64Array.of(.7, 0, 0));
    for (let i = 0; i < 1100; i++) {
      const previous = position;
      placement.write(districtObstacles(map, previous[0], previous[1], placement.capacity));
      run.step(step);
      position = run.read_bound(output);
      assert.ok(Math.abs(position[2] - previous[2]) < .25, id + ' follows a continuous road grade');
      if (!overCrossing && direction * (position[axis] - crossing) >= 0) overCrossing = [...position];
      if (direction * (position[axis] - finish) >= 0) break;
    }
    assert.ok(direction * (position[axis] - finish) >= 0 && overCrossing, id + ' completed the crossing with scenery at ' + [...position].map(x=>x.toFixed(2)).join(', '));
    return overCrossing;
  } finally {
    run.free();
  }
}

const crossings = [
  ['Fletcher Avenue', ['fletcher-overpass', 0, 1135.31, 1203], ['i65-under-fletcher', 1, -818.75, -756]],
  ['Bates Street', ['bates-overpass', 0, 1142, 1227], ['i65-under-bates', 1, -438, -388]],
  ['Virginia Avenue', ['virginia-overpass', 0, 1028.60, 1123], ['i65-under-virginia', 1, -1162.71, -1180]],
  ['New York Street', ['i65-elevated', 1, 447.54, 770], ['new-york-under-i65', 0, 1160.44, 1200]],
];
for (const [name, upperRoute, lowerRoute] of crossings) {
  const upper = await drive(...upperRoute);
  const lower = await drive(...lowerRoute);
  assert.ok(Math.hypot(upper[0] - lower[0], upper[1] - lower[1]) < 4, name + ' routes share the plan location');
  const difference = upper[2] - lower[2];
  assert.ok(difference > 5, name + ' vehicles remain on their selected road');
  console.log(name + ' completed with ' + difference.toFixed(2) + ' m between vehicle heights.');
}

// Pass the North Split bridge piers after leaving the downtown crossings.
await drive({id: 'north-split', east: 1291.319, north: 1138.5, heading: .24, up: 10.7895}, 1, 1197.24, 1227);
console.log('I-65 northbound passed the North Split piers.');
