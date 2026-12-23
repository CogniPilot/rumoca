import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {resolve} from 'node:path';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {loadFmuIndex, openFmuSession} from './viewer/fmu-session.mjs';

const [runtimePath, mapPath] = process.argv.slice(2);
if (!runtimePath || !mapPath) {
  throw new Error('Usage: node packages/sim/check-indianapolis-crossing.mjs RUNTIME_BUILD DISTRICTS_JSON');
}
const base = pathToFileURL(resolve(runtimePath) + '/');
const fetchFile = async url => new Response(await readFile(fileURLToPath(url)));
const entry = JSON.parse(await readFile(new URL('manifest.json', base)));
const index = await loadFmuIndex(new URL(entry.index, base).href, entry.sha256, {fetch: fetchFile});
const {spawns} = JSON.parse(await readFile(mapPath));

async function drive(start, axis, crossing, finish) {
  const spawn = spawns.find(row => row.id === start);
  assert.ok(spawn, start + ' has a starting point');
  const parameters = {
    'system.initialState[1]': spawn.east,
    'system.initialState[2]': spawn.north,
    'system.initialState[3]': spawn.heading,
    'system.initialState[7]': spawn.up,
  };
  const run = await openFmuSession({index, base, parameters, fetch: fetchFile, instanceName: start});
  try {
    const input = run.bind_inputs(JSON.stringify(['drive', 'brake', 'steering']));
    const output = run.bind_outputs(JSON.stringify(['chassisENU[1]', 'chassisENU[2]', 'chassisENU[3]']));
    const step = .02;
    let position = run.read_bound(output);
    assert.ok(Math.abs(position[axis] - [spawn.east, spawn.north][axis]) < .2, 'starts on the chosen route');
    let overCrossing;
    run.write_bound(input, Float64Array.of(.7, 0, 0));
    for (let i = 0; i < 1100; i++) {
      const previous = position;
      run.step(step);
      position = run.read_bound(output);
      assert.ok(Math.abs(position[2] - previous[2]) < .25, start + ' follows a continuous road grade');
      if (!overCrossing && position[axis] >= crossing) overCrossing = [...position];
      if (position[axis] >= finish) break;
    }
    assert.ok(position[axis] >= finish && overCrossing, start + ' completed the crossing');
    return overCrossing;
  } finally {
    run.free();
  }
}

const upper = await drive('bates-overpass', 0, 1142, 1227);
const lower = await drive('i65-under-bates', 1, -438, -388);
assert.ok(Math.hypot(upper[0] - lower[0], upper[1] - lower[1]) < 4, 'both routes pass the same plan location');
assert.ok(upper[2] - lower[2] > 5, 'the vehicle stays on the selected road at the crossing');
console.log('Bates Street and I-65 completed with ' + (upper[2] - lower[2]).toFixed(2) + ' m between vehicle heights.');
