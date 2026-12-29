import assert from 'node:assert/strict';
import test from 'node:test';
import {fmuFrame} from '../viewer/fmu-session.mjs';
import {bindMicroduck} from '../viewer/microduck-physics.mjs';
import {boardwalkPatrol} from '../viewer/microduck-patrol.mjs';
import {dispatchTaxis, rdd2Patrol, taxiGripOffset} from '../viewer/rdd2-patrol.mjs';
import {FleetStart, PatrolOrbit} from '../viewer/generated/scene-projections.mjs';

// A MicroDuck model that keeps what it is given, by input name.
function duck(names) {
  const given = {};
  const session = bindMicroduck({
    bind_inputs: json => JSON.parse(json), bind_outputs: json => JSON.parse(json), time: () => 0,
    write_bound(inputs, values) { fmuFrame(values, inputs.length, 'input'); inputs.forEach((name, i) => { given[name] = values[i]; }); },
  }, {terrain: false, rollers: false, tensor: values => values, scalarNames: () => [],
    variables: names.map(name => ({name, dimensions: [3]}))});
  return {given, session};
}

test('a model with a wind input is given the wind the page samples', () => {
  const {given, session} = duck(['windENU']);
  session.setWind([3, -4, 0]);
  assert.deepEqual(given, {'windENU[1]': 3, 'windENU[2]': -4, 'windENU[3]': 0});
});

test('a model without a wind input is given none', () => {
  const {given, session} = duck([]);
  session.setWind([3, -4, 0]);
  assert.deepEqual(given, {});
});

const trail = [[0, 0], [10, 0], [10, 8], [0, 8]];

test('patrol approaches the caller from its original side, turns to face it and settles', () => {
  const patrol = boardwalkPatrol(trail, () => 0);
  assert.deepEqual(patrol.site, {x: 1.4, y: 0});
  let sat = 0;
  const sample = (time, x, y, heading) => patrol.command({
    position: {x, y, z: 0}, heading, time, choraleTarget: {x: 2, y: 0, z: 0},
    sitNearby: () => { sat++; },
  });
  assert.equal(sample(0, 1.1, 0, 0)[0], .24);
  assert.equal(sample(.1, 1.55, -.17, -1)[0], 0);
  assert.equal(sat, 0);
  sample(.2, 1.55, -.17, Math.atan2(.17, .45));
  assert.equal(sat, 1);
  sample(.3, 2.45, .17, Math.PI);
  assert.equal(sat, 1, 'crossing the singer must not move an assigned seat');
});

test('chorus settling measures uninterrupted time in the seat', () => {
  const patrol = boardwalkPatrol([...trail, trail[0]], () => 0);
  let sits = 0;
  const at = (time, x = 1.55) => patrol.command({
    position: {x, y: -.17, z: 0}, heading: Math.PI, time,
    choraleTarget: {x: 2, y: 0, z: 0}, sitNearby: () => { sits++; },
  });
  at(0);
  at(1, 1.1);
  at(1.1);
  at(2.29);
  assert.equal(sits, 0);
  at(2.31);
  assert.equal(sits, 1);
});

test('rollers brake to hold a glance and clear their velocity estimate when the clock resets', () => {
  const patrol = boardwalkPatrol(trail, () => 0, true, 1);
  const sample = (time, x) => patrol.command({time, position: {x, y: 0, z: 0}, heading: 0});
  assert.deepEqual(sample(0, 1.4), [.6, 0, 0]);
  assert.equal(sample(.1, 1.6)[0], -.5);
  assert.equal(sample(8, 1.6)[2], -.3);
  assert.deepEqual(sample(0, 1.4), [.6, 0, 0]);
});

test('radio arbitration respects the range and existing passengers regardless of packet order', () => {
  const plane = id => ({id, east: 0, north: 0, height: 0});
  const caller = (id, x) => ({id, beak: [x, 0, 0], call: true});
  const pilots = [plane('b'), plane('a'), {...plane('busy'), passenger: 'aboard'}];
  const riders = [caller('one', 1), caller('two', 90), caller('tooFar', 90.001),
    {...caller('blocked', 0), unavailable: true}, caller('aboard', 0)];
  const wanted = [['a', 'one'], ['b', 'two']];
  assert.deepEqual([...dispatchTaxis(pilots, riders)], wanted);
  assert.deepEqual([...dispatchTaxis(pilots.reverse(), riders.reverse())], wanted);
  assert.equal(dispatchTaxis([plane('x')], [caller('beyond', 90.001)]).size, 0);
  assert.equal(taxiGripOffset([0, 0, 0], [1, 0, 0], [.083, 0, 0]), .075);
  assert.equal(taxiGripOffset([0, 0, 0], [1, 0, 0], [.1, 0, 0]), undefined);
});

test('a pad launch uses the fractional final guidance step and retains its phase clock', () => {
  const advance = rdd2Patrol([3, 4, 5], undefined, 0);
  const job = {ducks: [], actors: []};
  const pad = advance(0, job);
  assert.deepEqual([pad.east, pad.north, pad.height, pad.phase], [3, 4, 5.12, 0]);
  advance(.5, job);
  advance(1, job);
  assert.equal(advance(1.499, job).phase, 0);
  const climb = advance(1.5, job);
  assert.equal(climb.phase, 1);
  assert.equal(climb.entered, 1.5);
  assert.equal(advance(1.500000001, job).height, climb.height);
  assert.equal(advance(1.57, job).entered, 1.5);
});

test('the taxi pays out, latches at the crossbar and follows the passenger clock until release', () => {
  const inputs = {};
  const rope = {
    set(key, value) { inputs[key] = value; },
    get(name) {
      assert.equal(name, 'nodes');
      const nodes = Array(36).fill(0);
      nodes[32] = -inputs.paidLength;
      return nodes;
    },
  };
  const fly = rdd2Patrol([0, 0, 0], [0, 0, 1.62, 0], 0, undefined, rope);
  const rider = {id: 'duck', beak: [0, 0, .067], beakHeight: .067, grab: true, call: true, clock: 0};
  const job = {deck: [10, 0, 1], actors: [], ducks: [rider], dispatch: rider.id};
  let pose;
  for (let i = 1; i < 80; i++) {
    rider.clock = i * .04;
    pose = fly(rider.clock, job);
    if (pose.coupled) break;
    assert.equal(pose.phase, 3);
    assert.equal(inputs.grasp, 0);
  }
  assert.equal(pose.phase, 4);
  assert.equal(inputs.grasp, 1);
  assert.equal(inputs.gripLimit, 12.7);
  assert.ok(inputs.jaw.every(Number.isFinite));
  const last = pose.time;
  pose = fly(last + 1, job);
  assert.ok(Math.abs(pose.time - last - .04) < 1e-9);
  assert.equal(fly(last + 1.1, job).time, pose.time);
  rider.release = true;
  rider.clock += .04;
  pose = fly(last + 1.2, job);
  assert.equal(pose.phase, 6);
  assert.equal(pose.passenger, '');
  assert.equal(inputs.grasp, 0);
});

test('the patrol ellipse starts on the chosen pose and preserves the submerged depth', () => {
  const input = {centerEast: 2, centerNorth: -3, a: 20, b: 7, speed: 1.1, height: -5.5, surface: 0,
    slot: 1, phase: .2, offset: 0, assigned: 0, stamp: 12, started: 12, placed: 1,
    launchEast: -44, launchNorth: 24, launchHeight: -18, launchYaw: 1};
  const sample = PatrolOrbit(input);
  assert.deepEqual([sample.east, sample.north, sample.up], [-44, 24, -18]);
  assert.ok(Math.abs(sample.heading - 1) < 1e-12);
  assert.equal(FleetStart({utc: 303, countdown: 296.7}).signalTime, 600);
});
