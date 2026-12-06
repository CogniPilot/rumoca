// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import { mkdtemp, readFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';
import { groundGeometryBindings } from './pack-ground-geometry.mjs';

const [archive, trace, webDirectory, transpiler] = process.argv.slice(2);
assert(transpiler, 'Usage: node compare-packed-plane-mesh.mjs PROBE.fmu TRACE.json MICRODUCK_WEB JCO_MODULE');
const { buildFmu, writeBuildFiles } = await import(pathToFileURL(resolve(webDirectory, 'scripts/build-fmu.mjs')));
const { loadFmuIndex, openFmuSession } = await import(pathToFileURL(resolve(webDirectory, 'site/fmu-session.js')));
const { groundGeometry: { floor, meshes }, frames } = JSON.parse(await readFile(trace, 'utf8'));
const directory = await mkdtemp(join(tmpdir(), 'duck-packed-ground-'));

function indexed(name, ...shape) {
  const indices = shape.reduce((prefixes, width) => prefixes.flatMap(prefix =>
    Array.from({length: width}, (_, i) => [...prefix, i + 1])), [[]]);
  return indices.map(indices => indices.length ? `${name}[${indices.join(',')}]` : name);
}

let session;
try {
  const { indexFile, indexSha256, files } = await buildFmu(await readFile(archive), { jco: resolve(transpiler) });
  await writeBuildFiles(directory, files);
  const base = pathToFileURL(join(directory, indexFile));
  const fetch = async url => new Response(await readFile(new URL(url)));
  const index = await loadFmuIndex(base, indexSha256, { fetch });
  const [bodyCount] = index.variables.find(variable => variable.name === 'bodyOrigin').dimensions;
  const count = meshes.length;
  session = await openFmuSession({ index, base, fetch });
  for (const [name, shape, values] of groundGeometryBindings(meshes)) {
    session.write_bound(session.bind_inputs(JSON.stringify(indexed(name, ...shape))), Float64Array.from(values));
  }
  const input = session.bind_inputs(JSON.stringify([
    ...indexed('bodyOrigin', bodyCount, 3), ...indexed('bodyRotation', bodyCount, 3, 3),
    ...indexed('planeOrigin', 3), ...indexed('planeNormal', 3), 'margin',
  ]));
  const output = session.bind_outputs(JSON.stringify([
    ...indexed('count', count), ...indexed('gap', count, 3), ...indexed('point', count, 3, 3),
    'sphereGap', ...indexed('spherePoint', 3),
  ]));
  const packets = frames.map(frame => {
    const plane = frame.groundGeometries[0];
    return Float64Array.from([
      ...frame.bodyPosition.slice(0, 3 * bodyCount), ...frame.bodyRotation.slice(0, 9 * bodyCount),
      ...plane.slice(0, 3), plane[5], plane[8], plane[11], 0,
    ]);
  });
  function advance(packet) {
    session.write_bound(input, packet);
    return session.read_bound(output);
  }
  let total = 0, sphereCount = 0, maximumGap = 0, maximumPoint = 0;
  const sphereOffset = 13 * count;
  for (const [i, frame] of frames.entries()) {
    const actual = advance(packets[i]);
    for (const [mesh, { geom }] of meshes.entries()) {
      const expected = frame.contacts.filter(contact => contact.geomA === floor && contact.geomB === geom);
      assert.equal(actual[mesh], expected.length, `${frame.task} tick ${frame.tick}, geom ${geom} contact count`);
      for (const [k, contact] of expected.entries()) {
        const gap = Math.abs(actual[count + 3 * mesh + k] - contact.distance);
        const pointOffset = 4 * count + 9 * mesh + 3 * k;
        const point = Math.max(...contact.position.map((value, axis) => Math.abs(actual[pointOffset + axis] - value)));
        assert(gap < 1e-10 && point < 1e-10, `${frame.task} tick ${frame.tick}, geom ${geom}, witness ${k}: gap ${gap}, point ${point}`);
        maximumGap = Math.max(maximumGap, gap);
        maximumPoint = Math.max(maximumPoint, point);
        total++;
      }
    }
    const sphere = frame.contacts.find(contact => contact.geomA === floor && contact.bodyB === bodyCount);
    assert.equal(actual[sphereOffset] < 0, Boolean(sphere), `${frame.task} tick ${frame.tick}, sphere contact`);
    if (sphere) {
      const gap = Math.abs(actual[sphereOffset] - sphere.distance);
      const point = Math.max(...sphere.position.map((value, axis) => Math.abs(actual[sphereOffset + 1 + axis] - value)));
      assert(gap < 1e-10 && point < 1e-10, `${frame.task} tick ${frame.tick}, sphere: gap ${gap}, point ${point}`);
      maximumGap = Math.max(maximumGap, gap);
      maximumPoint = Math.max(maximumPoint, point);
      sphereCount++;
    }
  }
  assert(total > 0, 'The reference contained no mesh-to-plane contacts');
  const repetitions = 10;
  const start = performance.now();
  for (let repeat = 0; repeat < repetitions; repeat++)
    for (const packet of packets) advance(packet);
  console.log(JSON.stringify({
    frames: frames.length, meshes: count, points: total, sphereCount, maximumGap, maximumPoint,
    microsecondsPerFrame: 1000 * (performance.now() - start) / (repetitions * frames.length),
  }));
} finally {
  session?.free();
  await rm(directory, { recursive: true, force: true });
}
