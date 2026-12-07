// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {mkdtemp, readFile, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join, resolve} from 'node:path';
import {pathToFileURL} from 'node:url';

const [archive, microduckWeb, jco] = process.argv.slice(2);
assert(jco, 'Usage: node check-ocean-boardwalk.mjs BOARDWALK_GEOMETRY.fmu MICRODUCK_WEB JCO_MODULE');
const {buildFmu, writeBuildFiles} = await import(pathToFileURL(resolve(microduckWeb, 'scripts/build-fmu.mjs')));
const {loadFmuIndex, openFmuSession} = await import(pathToFileURL(resolve(microduckWeb, 'site/fmu-session.js')));
const staging = await mkdtemp(join(tmpdir(), 'rumoca-boardwalk-contact-'));
let simulation;

const names = (name, n) => Array.from({length: n}, (_, i) => `${name}[${i + 1}]`);
const matrix = (name, rows, columns) => Array.from({length: rows * columns}, (_, i) =>
  `${name}[${1 + Math.floor(i / columns)},${1 + i % columns}]`);
const walkingPatches = [
  [5.86799,1.90163], [5.95881,1.99032], [6.04390,2.07849], [6.11644,2.17209],
  [6.18479,2.26319], [6.24674,2.35389], [6.30310,2.44381], [6.34675,2.53693],
];

try {
  const {indexFile, indexSha256, files} = await buildFmu(await readFile(archive), {jco: resolve(jco)});
  await writeBuildFiles(staging, files);
  const fetch = async url => new Response(await readFile(new URL(url)));
  const base = pathToFileURL(join(staging, indexFile));
  const index = await loadFmuIndex(base, indexSha256, {fetch});
  simulation = await openFmuSession({index, base, fetch});
  const inputs = simulation.bind_inputs(JSON.stringify([...matrix('location', 2, 2), ...names('lift', 2)]));
  const queries = Object.fromEntries([
    ['supported', names('supported', 2)], ['height', names('height', 2)], ['facet', names('facet', 2)],
    ['normal', matrix('normal', 6, 3)], ['owner', names('owner', 6)], ['gap', names('gap', 6)],
    ['count', ['count']], ['complete', ['complete']],
  ].map(([key, refs]) => [key, simulation.bind_outputs(JSON.stringify(refs))]));
  let tick = 0;
  function query(left, right, lift = [0.023,0.023]) {
    simulation.write_bound(inputs, Float64Array.of(...left, ...right, ...lift));
    simulation.advance_to(++tick / 50);
    const sample = Object.fromEntries(Object.entries(queries).map(([key, binding]) =>
      [key, Array.from(simulation.read_bound(binding))]));
    assert.equal(sample.complete[0], 1, 'finite hull witness capacity');
    const count = sample.count[0];
    assert(sample.gap.slice(0, count).every(gap => gap < 0), 'penetrating hull witnesses only');
    const owners = sample.owner.slice(0, count);
    return {...sample, owners};
  }
  const twoFeet = query(walkingPatches[2], walkingPatches[4]);
  assert.deepEqual(twoFeet.supported, [1,1]);
  assert.notEqual(twoFeet.facet[0], twoFeet.facet[1]);
  assert(Math.abs(twoFeet.height[0] - 0.10294) < 0.0001);
  assert(Math.abs(twoFeet.height[1] - 0.12761) < 0.0001);
  assert(twoFeet.owners.includes(1) && twoFeet.owners.includes(2));
  const firstNormals = [];
  for (let i = 0; i < twoFeet.count[0]; i++) {
    const normal = twoFeet.normal.slice(3 * i, 3 * i + 3);
    assert(Math.abs(Math.hypot(...normal) - 1) < 1e-12);
    assert(normal[2] > 0.98 && Math.hypot(normal[0], normal[1]) > 0.04);
    firstNormals[twoFeet.owners[i] - 1] ??= normal;
  }
  assert(Math.abs(firstNormals[0][1] - firstNormals[1][1]) > 0.02, 'contacts preserve the different authored grades');

  let minimumHeight = Infinity;
  let maximumHeight = -Infinity;
  for (let step = 1; step < walkingPatches.length; step++) {
    const stance = 1 + step % 2;
    const lifts = stance === 1 ? [0.023,0.11] : [0.11,0.023];
    const sample = query(walkingPatches[step - 1], walkingPatches[step], lifts);
    assert.deepEqual(sample.supported, [1,1]);
    assert(sample.owners.length > 0 && sample.owners.every(owner => owner === stance));
    minimumHeight = Math.min(minimumHeight, ...sample.height);
    maximumHeight = Math.max(maximumHeight, ...sample.height);
  }
  assert(maximumHeight - minimumHeight > 0.07, 'traverse a measured grade while alternating support');

  const seam = query([0,0], [80,80]);
  assert.deepEqual(seam.supported, [0,0], 'the authored gap contains no point surface');
  assert(seam.owners.length > 0 && seam.owners.every(owner => owner === 1), 'a hull spans both adjacent planks');
  const outside = query([1.01,-0.80], [1.01,-0.90]);
  assert.deepEqual(outside.supported, [0,0]);
  assert.deepEqual(outside.owners, []);
  const under = query(walkingPatches[2], walkingPatches[4], [-0.10,-0.10]);
  assert.deepEqual(under.owners, [], 'one-sided top faces cannot catch a hull entirely below the deck');
  const bridge = query([0.1,-1.7], [0.1,-2.0]);
  assert(bridge.facet.every(facet => facet > 368), 'footbridge positions use their own authored facets');
  assert(bridge.owners.includes(1) && bridge.owners.includes(2));

  console.log(JSON.stringify({
    distinctSupportFacets: twoFeet.facet, distinctSurfaceHeights: twoFeet.height,
    alternatingStances: walkingPatches.length - 1, elevationChange: maximumHeight - minimumHeight,
    hullSpansVisibleGap: true, noContactsOutsideOrBelow: true, bridgeFacets: bridge.facet,
  }));
} finally {
  simulation?.free();
  await rm(staging, {recursive: true, force: true});
}
