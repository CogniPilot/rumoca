import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {resolve} from 'node:path';
import {pathToFileURL} from 'node:url';
import {loadFmuIndex, openFmuSession} from './viewer/fmu-session.mjs';

// Run against a built Ocean.Scenarios.DroneFlight component. A scripted fleet
// launch makes each drop repeatable, independent of race timing and waves.
if (!process.argv[2]) throw Error('Usage: node check-flight-contact.mjs FLIGHT_RUNTIME_DIRECTORY');
const base = pathToFileURL(resolve(process.argv[2]) + '/');
const fetch = async url => new Response(await readFile(new URL(url)));
const entry = await (await fetch(new URL('manifest.json', base))).json();
const index = await loadFmuIndex(new URL(entry.index, base).href, entry.sha256, {fetch});
const vector = (name, size) => Array.from({length: size}, (_, i) => 'drone.' + name + '[' + (i + 1) + ']');
const outputs = [...vector('position', 3), ...vector('deckWrench', 12), 'drone.onCarrier'];

async function withDrone(parameters, run) {
  const session = await openFmuSession({index, base, fetch, parameters});
  try {
    session.set_inputs(JSON.stringify([['useFleetCourse', 1], ['motorCut', 1], ['flightManual', 1],
      ['seaState', 0], ['windSpeed', 0], ['windBearing', .38], ['epoch', 1780000000]]));
    const read = session.bind_outputs(JSON.stringify(outputs));
    let ticks = 0;
    const step = () => {
      session.step(.01);
      ticks++;
      const values = session.read_bound(read);
      assert.ok(values.every(Number.isFinite), 'non-finite contact state');
      return values;
    };
    run(step, inputs => session.set_inputs(JSON.stringify(inputs)));
    assert.ok(Math.abs(session.time() - ticks / 100) < 1e-8);
  } finally {
    session.free();
  }
}

async function drop(site, x, y, z) {
  const parameters = {'drone.origin[1]': x, 'drone.origin[2]': y, 'drone.airborneStartAltitude': z};
  await withDrone(parameters, step => {
    let peak = 0, slowest = 0, carrier;
    for (let i = 0; i < 50; i++) {
      const start = performance.now();
      const values = step();
      slowest = Math.max(slowest, performance.now() - start);
      carrier = values[15];
      if (carrier) continue; // A secured drone only applies its weight to the boat.
      const position = values.slice(0, 3), force = values.slice(3, 6), moment = values.slice(6, 9);
      const reaction = values.slice(9, 12), boatMoment = values.slice(12, 15);
      for (let j = 0; j < 3; j++) {
        assert.ok(Math.abs(force[j] + reaction[j]) < 1e-6, site + ' reaction force');
        // Compare moments about the boat origin, fixed at (0, 0, 0).
        const k = (j + 1) % 3, l = (j + 2) % 3;
        const shift = position[k] * force[l] - position[l] * force[k];
        assert.ok(Math.abs(moment[j] + boatMoment[j] + shift) < 1e-6, site + ' reaction moment');
      }
      peak = Math.max(peak, Math.hypot(...force));
    }
    if (site === 'clear') assert.equal(peak, 0, 'contact outside the launch');
    else assert.ok(peak > 1, site + ' missing contact');
    assert.equal(Boolean(carrier), site === 'roof', site + ' pad capture');
    console.log(site, 'peak force', peak.toFixed(1), 'N, longest step', slowest.toFixed(1), 'ms');
  });
}

await drop('bow', 2.5, .3, 1.12);
await drop('mast', 2.45, .1, 1.8);
await drop('roof', 0, 0, 2.48);
await drop('foredeck', 1.7, 0, 1.2);
await drop('stern', -2, 0, 1.4);
await drop('clear', 0, 2, 2.48);

await withDrone({'drone.carrierLaunch': true}, (step, set) => {
  const rest = step()[2];
  set([['motorCut', 0], ['flightPilot[3]', 1]]);
  let frame;
  for (let i = 0; i < 30; i++) frame = step();
  assert.equal(frame[15], 0, 'must be free once above the roof');
  assert.ok(frame[2] > rest + .02, 'climb must lift the feet');
  set([['motorCut', 1], ['flightPilot[3]', 0]]);
  for (let i = 0; i < 120; i++) frame = step();
  assert.equal(frame[15], 1, 'interrupted takeoff must settle back onto the pad');
  assert.ok(Math.abs(frame[2] - rest) < .005, 'disarmed above the pad');
});

// Start outside the capture zone so only the feet can resist sliding.
// Roll the deck by 0.1 rad and turn it at a steady 0.15 rad/s.
await withDrone({'drone.origin[1]': .46, 'drone.origin[2]': 0, 'drone.airborneStartAltitude': 2.47}, (step, set) => {
  set([['fleetCommittee[5]', .1], ['fleetCommittee[3]', .012], ['fleetCommittee[12]', .15]]);
  let settled, drift = 0;
  for (let i = 1; i <= 200; i++) {
    const yaw = .15 * i * .01;
    set([['fleetCommittee[4]', yaw]]);
    const frame = step();
    assert.equal(frame[15], 0, 'off-center contact must not engage the pad latch');
    const x = Math.cos(yaw) * frame[0] + Math.sin(yaw) * frame[1];
    const y = Math.cos(yaw) * frame[1] - Math.sin(yaw) * frame[0];
    if (i === 100) settled = [x, y];
    if (settled) drift = Math.max(drift, Math.hypot(x - settled[0], y - settled[1]));
  }
  console.log('roof slip over one second', (1000 * drift).toFixed(2), 'mm');
  assert.ok(drift < .002, 'feet slipping on the moving roof');
});
