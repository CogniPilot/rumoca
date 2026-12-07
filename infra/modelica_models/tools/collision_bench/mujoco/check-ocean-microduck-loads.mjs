// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';

const [probe, legacy, microduckWeb, jco] = process.argv.slice(2);
assert(jco, 'Usage: node check-ocean-microduck-loads.mjs LOADS.fmu OCEAN_LEGACY.fmu MICRODUCK_WEB JCO_MODULE');
const {buildFmu, writeBuildFiles} = await import(pathToFileURL(resolve(microduckWeb, 'scripts/build-fmu.mjs')));
const {loadFmuIndex, openFmuSession} = await import(pathToFileURL(resolve(microduckWeb, 'site/fmu-session.js')));
const staging = await mkdtemp(join(tmpdir(), 'rumoca-ocean-microduck-loads-'));
const fetch = async url => new Response(await readFile(new URL(url)));
const vector = (name, n) => Array.from({length: n}, (_, i) => `${name}[${i + 1}]`);
const point = (name, body) => [1,2,3].map(axis => `${name}[${body},${axis}]`);
const matrix = name => [1,2,3].flatMap(row => [1,2,3].map(column => `${name}[${row},${column}]`));
const read = (session, names) => Array.from(session.read_values(JSON.stringify(names)));
const add = (a, b) => a.map((v, i) => v + b[i]);
const sub = (a, b) => a.map((v, i) => v - b[i]);
const mult = (a, s) => a.map(v => v * s);
const dot = (a, b) => a.reduce((sum, v, i) => sum + v * b[i], 0);
const cross = ([a,b,c], [x,y,z]) => [b * z - c * y, c * x - a * z, a * y - b * x];
const rows = matrix => [matrix.slice(0, 3), matrix.slice(3, 6), matrix.slice(6, 9)];
const near = (a, b, field) => {
  assert.equal(a.length, b.length);
  const error = Math.max(...a.map((value, i) => Math.abs(value - b[i])));
  assert(error < 2e-9, `${field} error ${error}, actual ${a}, reference ${b}`);
  return error;
};
async function open(archive, directory) {
  const {indexFile, indexSha256, files} = await buildFmu(await readFile(archive), {jco: resolve(jco)});
  const destination = join(staging, directory);
  await writeBuildFiles(destination, files);
  const base = pathToFileURL(join(destination, indexFile));
  const index = await loadFmuIndex(base, indexSha256, {fetch});
  return openFmuSession({index, base, fetch});
}

const environment = [
  'gripActive', ...vector('gripTarget', 3), ...vector('gripVelocity', 3),
  'waterHeight', ...vector('waterVelocity', 3),
];
let reference;
let candidate;
try {
  reference = await open(legacy, 'legacy');
  candidate = await open(probe, 'articulated');
  const sendLegacy = reference.bind_inputs(JSON.stringify(environment));
  const sendCandidate = candidate.bind_inputs(JSON.stringify([
    ...vector('position', 22), ...vector('velocity', 21), ...environment,
  ]));
  const fields = {
    gripForce: vector('gripForce', 3), gripUtilization: ['gripUtilization'],
    beakPosition: vector('beakPosition', 3), beakVelocity: vector('beakVelocity', 3),
    gripCapacity: ['gripCapacity'], waterForce: vector('waterForce', 3),
    waterTorque: vector('waterTorque', 3), immersedFraction: ['immersedFraction'],
  };
  let maxDifference = 0;
  let count = 0;
  function verify(label, active, offset, waterOffset, current) {
    const origin = read(reference, vector('plant.trunk.r_0', 3));
    const worldToTrunk = rows(read(reference, matrix('plant.trunk.frame_a.R.T')));
    const q = [...origin, ...read(reference, vector('plant.trunk.Q', 4)), ...read(reference, vector('jointPosition', 15))];
    const v = [
      ...read(reference, vector('plant.trunk.v_0', 3)),
      ...read(reference, vector('plant.trunk.frame_a.R.w', 3)),
      ...read(reference, vector('jointVelocity', 15)),
    ];
    const beak = read(reference, fields.beakPosition);
    const beakVelocity = read(reference, fields.beakVelocity);
    const input = [active, ...add(beak, offset), ...beakVelocity, origin[2] + waterOffset, ...current];
    reference.write_bound(sendLegacy, Float64Array.from(input));
    candidate.write_bound(sendCandidate, Float64Array.from([...q, ...v, ...input]));

    const old = Object.fromEntries(Object.entries(fields).map(([key, names]) => {
      const from = read(reference, names);
      maxDifference = Math.max(maxDifference, near(read(candidate, names), from, label + ' ' + key));
      return [key, from];
    }));
    const torque = add(old.waterTorque, cross(sub(old.beakPosition, origin), old.gripForce));
    const expected = [...add(old.waterForce, old.gripForce), ...worldToTrunk.map(row => dot(row, torque)),
      ...new Array(15).fill(0)];
    // The four neck/head hinges carry the grasp force through their actual legacy axes.
    for (const body of [7,8,9,10]) {
      const anchor = read(reference, point('bodyPosition', body));
      const axis = [1,2,3].map(row => `bodyRotation[${body},${row},3]`);
      expected[body + 4] = dot(read(reference, axis), cross(sub(old.beakPosition, anchor), old.gripForce));
    }
    const effort = read(candidate, vector('effort', 21));
    near(effort, expected, label + ' force and moments');
    near(read(candidate, vector('stepEffort', 21)), effort, label + ' telemetry-free step effort');
    const legacyPower = dot(old.waterForce, v.slice(0, 3)) + dot(old.waterTorque,
      read(reference, vector('wetOmega', 3))) + dot(old.gripForce, old.beakVelocity);
    near([dot(effort, v)], [legacyPower], label + ' virtual work');
    count++;
    return old;
  }
  const dry = verify('dry and released', 0, [0.03,0,0], -0.3, [0.5,-0.2,0.1]);
  assert([...dry.gripForce, ...dry.waterForce, ...dry.waterTorque].every(value => value === 0));
  assert(dry.gripCapacity[0] > 0 && dry.gripUtilization[0] === 0);
  assert(read(candidate, vector('stepEffort', 21)).every(value => value === 0));
  const partial = verify('half wet at release threshold', 0.5, [0.01,0,0], 0, [0.5,-0.2,0.1]);
  near(partial.immersedFraction, [0.5], 'partial immersion');
  assert(partial.gripForce.every(value => value === 0));
  const held = verify('unsaturated grip', 1, [0.009,0.001,-0.002], -0.2, [0,0,0]);
  assert(held.gripUtilization[0] > 0 && held.gripUtilization[0] < 1);

  const direction = [1,2,3].map(row => `bodyRotation[10,${row},3]`);
  const throat = read(reference, direction);
  const inward = verify('capped inward grip and fully immersed', 1, mult(throat, 0.28), 0.3, [0.4,-0.3,0.1]);
  const outward = verify('capped outward grip and fully immersed', 1, mult(throat, -0.28), 0.3, [0.4,-0.3,0.1]);
  assert(inward.gripCapacity[0] > outward.gripCapacity[0]);
  for (const value of [inward, outward]) {
    assert(value.gripUtilization[0] > 1 && value.immersedFraction[0] === 1);
    near([Math.hypot(...value.gripForce)], value.gripCapacity, 'saturated load equals capacity');
  }
  reference.advance_to(0.02);
  const moving = verify('moving and immersed', 1, [0.02,0.01,-0.02], 0.01, [0.5,-0.2,0.1]);
  assert(Math.hypot(...moving.beakVelocity) > 0.01 && Math.hypot(...moving.waterTorque) > 1e-6);
  console.log(JSON.stringify({cases: count, maxDifference, generalizedForceAndVirtualWork: true}));
} finally {
  reference?.free();
  candidate?.free();
  await rm(staging, {recursive: true, force: true});
}
