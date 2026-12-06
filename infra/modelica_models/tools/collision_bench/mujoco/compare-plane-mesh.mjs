// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import { mkdtemp, readFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { pathToFileURL } from 'node:url';

const [archive, reference, webDirectory, transpiler] = process.argv.slice(2);
assert(transpiler, 'Usage: node compare-plane-mesh.mjs PROBE.fmu TRACE.json MICRODUCK_WEB JCO_MODULE');
const { buildFmu, writeBuildFiles } = await import(pathToFileURL(resolve(webDirectory, 'scripts/build-fmu.mjs')));
const { loadFmuIndex, openFmuSession } = await import(pathToFileURL(resolve(webDirectory, 'site/fmu-session.js')));
const { groundGeometry: { floor, meshes }, frames } = JSON.parse(await readFile(reference, 'utf8'));
assert(frames.length > 0 && meshes.length > 0, 'The reference must contain poses and convex meshes');
const directory = await mkdtemp(join(tmpdir(), 'duck-mesh-plane-'));
const sessions = [];

function indexed(name, ...shape) {
  const indices = shape.reduce((prefixes, width) => prefixes.flatMap(prefix =>
    Array.from({length: width}, (_, i) => [...prefix, i + 1])), [[]]);
  return indices.map(indices => indices.length ? `${name}[${indices.join(',')}]` : name);
}
function packMesh(mesh, vertexSlots, edgeSlots) {
  const vertices = new Float64Array(3 * vertexSlots);
  const starts = new Float64Array(vertexSlots + 1);
  const neighbors = new Float64Array(edgeSlots).fill(1);
  let used = 0;
  for (const [i, vertex] of mesh.hull.entries()) {
    starts[i] = used + 1;
    vertices.set(mesh.vertices.slice(3 * (vertex.vertex - 1), 3 * vertex.vertex), 3 * i);
    neighbors.set(vertex.neighbors, used);
    used += vertex.neighbors.length;
  }
  starts.fill(used + 1, mesh.hull.length);
  return Float64Array.from([...vertices, ...starts, ...neighbors, mesh.radius,
    ...mesh.mountPosition, ...mesh.mountOrientation]);
}

try {
  const { indexFile, indexSha256, files } = await buildFmu(await readFile(archive), { jco: resolve(transpiler) });
  await writeBuildFiles(directory, files);
  const base = pathToFileURL(join(directory, indexFile));
  const fetch = async url => new Response(await readFile(new URL(url)));
  const index = await loadFmuIndex(base, indexSha256, { fetch });
  const vertexSlots = index.variables.find(variable => variable.name === 'vertices').dimensions[0];
  const edgeSlots = index.variables.find(variable => variable.name === 'neighbor').dimensions[0];
  const bindings = [];
  for (const mesh of meshes) {
    const session = await openFmuSession({ index, base, fetch });
    sessions.push(session);
    const geometry = session.bind_inputs(JSON.stringify([
      ...indexed('vertices', vertexSlots, 3), ...indexed('edgeStart', vertexSlots + 1),
      ...indexed('neighbor', edgeSlots), 'meshRadius', ...indexed('mountPosition', 3), ...indexed('mountOrientation', 4),
    ]));
    session.write_bound(geometry, packMesh(mesh, vertexSlots, edgeSlots));
    const input = session.bind_inputs(JSON.stringify([
      ...indexed('bodyOrigin', 3), ...indexed('bodyRotation', 3, 3),
      ...indexed('planeOrigin', 3), ...indexed('planeNormal', 3), 'margin',
    ]));
    const output = session.bind_outputs(JSON.stringify(['count', ...indexed('gap', 3), ...indexed('point', 3, 3)]));
    bindings.push({ input, output });
  }
  let total = 0, maximumGap = 0, maximumPoint = 0;
  const packets = frames.map(frame => {
    const plane = frame.groundGeometries[0];
    return meshes.map(({ body }) => {
      const slot = body - 1;
      return Float64Array.from([
        ...frame.bodyPosition.slice(3 * slot, 3 * (slot + 1)),
        ...frame.bodyRotation.slice(9 * slot, 9 * (slot + 1)),
        ...plane.slice(0, 3), plane[5], plane[8], plane[11], 0,
      ]);
    });
  });
  function advance(i, j) {
    const session = sessions[j], { input, output } = bindings[j];
    session.write_bound(input, packets[i][j]);
    return session.read_bound(output);
  }
  for (const [i, frame] of frames.entries()) {
    for (const [j, { geom }] of meshes.entries()) {
      const expected = frame.contacts.filter(contact => contact.geomA === floor && contact.geomB === geom);
      const actual = advance(i, j);
      assert.equal(actual[0], expected.length, `${frame.task} tick ${frame.tick}, geom ${geom} contact count`);
      for (const [k, contact] of expected.entries()) {
        const gap = Math.abs(actual[k + 1] - contact.distance);
        const point = Math.max(...contact.position.map((value, axis) => Math.abs(actual[4 + 3 * k + axis] - value)));
        assert(gap < 1e-10 && point < 1e-10,
          `${frame.task} tick ${frame.tick}, geom ${geom}, witness ${k}: gap ${gap}, point ${point}`);
        maximumGap = Math.max(maximumGap, gap);
        maximumPoint = Math.max(maximumPoint, point);
        total++;
      }
    }
  }
  const repetitions = 10;
  assert(total > 0, 'The reference contained no mesh-to-plane contacts');
  const start = performance.now();
  for (let repeat = 0; repeat < repetitions; repeat++) {
    for (let i = 0; i < frames.length; i++) for (let j = 0; j < meshes.length; j++) advance(i, j);
  }
  console.log(JSON.stringify({
    frames: frames.length, meshes: meshes.length, points: total, maximumGap, maximumPoint,
    microsecondsPerFrame: 1000 * (performance.now() - start) / (repetitions * frames.length),
  }));
} finally {
  for (const session of sessions.reverse()) session.free();
  await rm(directory,{recursive:true,force:true});
}
