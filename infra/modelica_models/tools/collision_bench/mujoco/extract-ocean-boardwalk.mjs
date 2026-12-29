// SPDX-License-Identifier: Apache-2.0
// Extract the published Ocean render mesh as exact, finite Modelica deck facets.
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFile, writeFile} from 'node:fs/promises';
import {resolve} from 'node:path';
import {fileURLToPath} from 'node:url';

const origin = [36, 36.9, 3.869223175048828];
const cell = 0.5;
const sourceSha256 = '0254e32e6282c79125f817d12057d63d837bf354a79b04d6b916c079836527b6';
function accessor(glb, raw, binary, index) {
  const a = glb.accessors[index];
  const view = glb.bufferViews[a.bufferView];
  const offset = binary + (view.byteOffset ?? 0) + (a.byteOffset ?? 0);
  const formats = {5123: ['readUInt16LE', 2], 5125: ['readUInt32LE', 4], 5126: ['readFloatLE', 4]};
  const [read, bytes] = formats[a.componentType];
  const width = {SCALAR: 1, VEC3: 3}[a.type];
  const stride = view.byteStride ?? width * bytes;
  return Array.from({length: a.count}, (_, row) =>
    Array.from({length: width}, (_, column) => raw[read](offset + row * stride + column * bytes)));
}

export async function loadBoardwalk(input) {
  const raw = await readFile(input);
  assert.equal(createHash('sha256').update(raw).digest('hex'), sourceSha256, 'expected the published Ocean boardwalk asset');
  assert.equal(raw.toString('ascii', 0, 4), 'glTF');
  const jsonEnd = 20 + raw.readUInt32LE(12);
  const binary = jsonEnd + 8;
  const glb = JSON.parse(raw.toString('utf8', 20, jsonEnd));
  const scene = glb.nodes[glb.scenes[glb.scene].nodes[0]];
  assert.equal(scene.extras.deckHeight, origin[2]);
  assert.equal(scene.name, 'Island boardwalk');
  return {origin: origin.slice(), sourceSha256, mesh(name) {
    const node = scene.children.map(index => glb.nodes[index]).find(node => node.name === name);
    assert(node, 'unknown boardwalk mesh ' + name);
    for (const key of ['translation', 'rotation', 'scale', 'matrix']) assert(!(key in node) && !(key in scene));
    const [primitive] = glb.meshes[node.mesh].primitives;
    assert(primitive.mode === undefined || primitive.mode === 4);
    // Ocean's vehicleShell rotates glTF Y-up into ENU Z-up.
    const points = accessor(glb, raw, binary, primitive.attributes.POSITION).map(([x, y, z]) =>
      [x - origin[0], -z - origin[1], y - origin[2]]);
    const indices = accessor(glb, raw, binary, primitive.indices).flat();
    return {points, indices};
  }};
}

function deckTriangles(boardwalk, name) {
  const {points, indices} = boardwalk.mesh(name);
  const result = [];
  for (let offset = 0; offset < indices.length; offset += 3) {
    const triangle = indices.slice(offset, offset + 3).map(index => points[index]);
    const [a, b, c] = triangle;
    const projectedArea = (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0]);
    if (projectedArea <= 0) continue;
    // The bridge also contains lower support timbers. Its authored walking
    // surface is the horizontal deck at the boardwalk alignment height.
    if (name === 'Helipad footbridge' && triangle.some(point => Math.abs(point[2]) > 1e-5)) continue;
    result.push(triangle);
  }
  return result;
}

function grid(triangles) {
  const points = triangles.flat();
  const minimum = [0, 1].map(axis => Math.floor(Math.min(...points.map(p => p[axis])) / cell));
  const maximum = [0, 1].map(axis => Math.floor(Math.max(...points.map(p => p[axis])) / cell));
  const cells = [0, 1].map(axis => maximum[axis] - minimum[axis] + 1);
  const bins = Array.from({length: cells[0] * cells[1]}, () => []);
  for (const [index, triangle] of triangles.entries()) {
    const lower = [0, 1].map(axis => Math.floor(Math.min(...triangle.map(p => p[axis])) / cell));
    const upper = [0, 1].map(axis => Math.floor(Math.max(...triangle.map(p => p[axis])) / cell));
    for (let row = lower[1]; row <= upper[1]; row++) {
      for (let column = lower[0]; column <= upper[0]; column++) {
        bins[column - minimum[0] + cells[0] * (row - minimum[1])].push(index + 1);
      }
    }
  }
  const first = [1];
  for (const facets of bins) first.push(first.at(-1) + facets.length);
  return {minimum: minimum.map(index => index * cell), cells, first, members: bins.flat()};
}

function rows(values, count) {
  const lines = [];
  for (let offset = 0; offset < values.length; offset += count) {
    lines.push(values.slice(offset, offset + count).join(', '));
  }
  return lines.join(',\n    ');
}

async function generate(input, output) {
  const boardwalk = await loadBoardwalk(input);
  const walk = deckTriangles(boardwalk, 'Walkable planks');
  const bridge = deckTriangles(boardwalk, 'Helipad footbridge');
  assert.equal(walk.length, 368);
  assert(bridge.length > 0);
  const triangles = [...walk, ...bridge];
  const index = grid(triangles);
  const heights = triangles.flat().map(point => point[2]);
  const normalBound = Math.max(...triangles.map(([a, b, c]) => {
    const [x, y, z] = b.map((value, i) => value - a[i]);
    const [u, v, w] = c.map((value, i) => value - a[i]);
    const normal = [y * w - z * v, z * u - x * w, x * v - y * u];
    return Math.hypot(...normal.slice(0, 2)) / Math.hypot(...normal);
  }));
  const result = `// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean;
package Boardwalk "Finite walking surfaces of the Ocean island boardwalk"
  // Extracted by extract-ocean-boardwalk.mjs from CogniPilot/ocean_web
  // commit 82a929b913b6f5538ced096d5da0ccd8c28f29d0, viewer/assets/island/boardwalk.glb.
  constant String sourceSha256 = "${sourceSha256}";
  constant Real origin[3](each unit="m") = Harbor.StartSites.boardwalkOrigin
    "Boardwalk frame origin in Ocean east, north, up";
  constant Integer plankFacets = ${walk.length};
  constant Integer bridgeFacets = ${bridge.length};
  constant Integer facetCount = plankFacets + bridgeFacets;
  constant Real heightRange[2](each unit="m") = {${Math.min(...heights)}, ${Math.max(...heights)}};
  constant Real maximumHorizontalNormal = ${normalBound + 1e-12};
  constant Real facets[facetCount, 9](each unit="m") = [
    ${triangles.map(triangle => triangle.flat().join(', ')).join(';\n    ')}]
    "Three consecutive local ENU vertices per upward-facing triangle";
  constant Real cellSize(unit="m") = ${cell};
  constant Real gridMinimum[2](each unit="m") = {${index.minimum.join(', ')}};
  constant Integer cells[2] = {${index.cells.join(', ')}};
  constant Integer cellFirst[product(cells) + 1] = {
    ${rows(index.first, 16)}};
  constant Integer cellFacets[${index.members.length}] = {
    ${rows(index.members, 16)}};
end Boardwalk;
`;
  await writeFile(output, result);
  console.log(`${walk.length} plank triangles, ${bridge.length} bridge triangles, ${index.members.length} indexed cell references`);
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const [input, output] = process.argv.slice(2);
  if (!input || !output) throw Error('Usage: node extract-ocean-boardwalk.mjs boardwalk.glb Boardwalk.mo');
  await generate(input, output);
}
