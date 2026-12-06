// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';

const [archive, microduckWeb, jco] = process.argv.slice(2);
assert(jco, 'Usage: node check-ocean-boardwalk-joint-stiction.mjs PROBE.fmu MICRODUCK_WEB JCO_MODULE');
const {buildFmu, writeBuildFiles} = await import(pathToFileURL(resolve(microduckWeb, 'scripts/build-fmu.mjs')));
const {openFmuSession} = await import(pathToFileURL(resolve(microduckWeb, 'site/fmu-session.js')));
const staging = await mkdtemp(join(tmpdir(), 'rumoca-boardwalk-joint-stiction-'));
let simulation;

// First held policy target and Euler endpoint from the pinned MuJoCo 3.11
// Ocean comparison. Both engines start at rest and have zero ground contacts.
const target = [
  -0.017101550102233888, -0.08405913378596307, -0.46394818686842915, 0.09060832659006118,
  0.2976673214435578, 0.2507841381788254, 0.2778198930978775, -0.036540403962135315,
  -0.047441840171813965, 0, 0.04300731718540192, 0.12139736752510072, 0.4908754967242479,
  -0.024508856108784678, -0.294740682721138,
];
const reference = [
  -0.0021084838525487655, -0.0002623784968828502, -0.049751131167196795, -0.008019295871167759,
  -0.011359383893164382, 0.015597658416781759, -0.010074292146586434, 0.0003791638218890547,
  -0.0008658755085065973, 0.1079030103789294, -0.19250810652609862, -0.10083936862048053,
  -0.08925907973394928, -0.034335551711149576, -0.0485629594614336, 0.000040345924317354285,
  0.04451290681535819, 0.028755440784540634, 0.02434325908225281, -0.022679581097827632,
  0.19716850281817475,
];
const names = (name, n) => Array.from({length: n}, (_, i) => `${name}[${i + 1}]`);

try {
  const {index, indexFile, files} = await buildFmu(await readFile(archive), {jco: resolve(jco)});
  await writeBuildFiles(staging, files);
  simulation = await openFmuSession({
    index,
    base: pathToFileURL(join(staging, indexFile)),
    fetch: async url => new Response(await readFile(new URL(url))),
  });
  const input = simulation.bind_inputs(JSON.stringify(names('policyPosition', target.length)));
  const output = simulation.bind_outputs(JSON.stringify([
    ...names('velocity', reference.length), 'contactCount', 'solverConverged',
  ]));
  const initial = simulation.read_bound(output);
  assert(initial.slice(0, reference.length).every(value => value === 0), 'The initial state must be at rest');
  simulation.write_bound(input, Float64Array.from(target));
  simulation.advance_to(0.005);
  const values = simulation.read_bound(output);
  const [contactCount, converged] = values.slice(reference.length);
  const velocityError = Math.max(...reference.map((value, i) => Math.abs(value - values[i])));
  assert.equal(contactCount, 0, 'The fixture must have zero geometric contacts');
  assert.equal(converged, 1, 'The bounded dry-friction solve must converge');
  assert(velocityError < 5e-8, `First-step velocity error ${velocityError} exceeds the pinned reference tolerance`);
  // Change the scene on the same robot. A stationary support under the left
  // sole should develop a normal reaction, then disappear on the release tick.
  const world = simulation.bind_inputs(JSON.stringify([
    'activeContacts', 'contactBody[1]', 'contactPoint[1,2]', 'contactPoint[1,3]',
    'contactNormal[1,3]', 'contactGap[1]',
  ]));
  const reaction = simulation.bind_outputs(JSON.stringify(['soleForce[1]', 'soleForce[2]', 'contactCount', 'solverConverged']));
  simulation.write_bound(world, Float64Array.of(1, 6, 0.018, -0.12, 1, -0.002));
  simulation.advance_to(0.010);
  const [left, right, supported, supportConverged] = simulation.read_bound(reaction);
  assert(left > 0 && right === 0 && supported === 1 && supportConverged === 1, 'Expected a left-sole reaction');
  simulation.write_bound(world, Float64Array.of(0, 6, 0.018, -0.12, 1, -0.002));
  simulation.advance_to(0.015);
  assert.deepEqual(Array.from(simulation.read_bound(reaction)), [0, 0, 0, 1]);
  console.log(JSON.stringify({velocityError, contactCount, converged: true, supportForce: left}));
} finally {
  simulation?.free();
  await rm(staging, {recursive: true, force: true});
}
