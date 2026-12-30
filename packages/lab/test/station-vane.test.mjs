import assert from 'node:assert/strict';
import test from 'node:test';
import {fmuFrame} from '../viewer/fmu-session.mjs';
import {vaneMotion} from '../viewer/station-vane.mjs';

// A vane that turns toward the wind it was last given, at one radian a second.
function vane() {
  let wind = [0, 0], angle = 0;
  const steps = [];
  return {steps, bind_inputs: names => JSON.parse(names), bind_outputs: names => JSON.parse(names),
    write_bound(names, values) { fmuFrame(values, names.length, 'input'); wind = [...values]; },
    step(dt) { steps.push(dt); angle += dt * Math.sign(Math.atan2(wind[1], wind[0]) - angle); },
    read_bound: () => Float64Array.of(angle)};
}

test('the vane turns with the wind of every frame', () => {
  const mesh = {rotation: {z: 0}}, sim = vane();
  let wind = [0, 5, 0];
  const update = vaneMotion(sim, mesh, () => wind);
  update(10);
  assert.equal(sim.steps.length, 0, 'the first frame only sets the time');
  update(10.1);
  assert.ok(Math.abs(mesh.rotation.z - .1) < 1e-12);
  wind = [0, -5, 0];
  update(10.2);
  assert.ok(Math.abs(mesh.rotation.z) < 1e-12);
});

test('a long gap moves the vane at most one second, in short steps', () => {
  const sim = vane(), update = vaneMotion(sim, {rotation: {z: 0}}, () => [0, 5, 0]);
  update(0); update(60);
  assert.ok(Math.abs(sim.steps.reduce((sum, dt) => sum + dt, 0) - 1) < 1e-9);
  assert.ok(Math.max(...sim.steps) <= .04);
});
