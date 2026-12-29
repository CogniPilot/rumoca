import assert from 'node:assert/strict';
import {test} from 'node:test';
import {BufferGeometry, Float32BufferAttribute} from '../viewer/vendor/three.module.mjs';
import {modelicaMeshBuffers} from '../viewer/modelica-mesh-buffers.mjs';

globalThis.GPUBufferUsage = {COPY_DST: 1, VERTEX: 2, INDEX: 4};

test('WebGPU updates deformed cloth and rigging buffers in place', () => {
  const writes = [];
  const device = {
    createBuffer: ({size}) => ({size, destroy() { this.destroyed = true; }}),
    queue: {writeBuffer(buffer, offset, values) {
      writes.push({buffer, values: values.slice()});
    }},
  };
  const geometry = new BufferGeometry();
  const position = new Float32BufferAttribute([0, 0, 0, 1, 0, 0, 0, 1, 0], 3);
  const uv = new Float32BufferAttribute([0, 0, 1, 0, 0, 1], 2);
  geometry.setAttribute('position', position);
  geometry.setAttribute('uv', uv);
  geometry.setIndex([0, 1, 2]);
  const mesh = modelicaMeshBuffers(device);
  const {vertex, index} = mesh(geometry);
  assert.deepEqual(writes.map(write => write.buffer), [vertex, index]);

  mesh(geometry);
  assert.equal(writes.length, 2, 'Static frames reuse both uploads');

  position.setZ(2, 1);
  uv.setY(2, .5);
  position.needsUpdate = uv.needsUpdate = true;
  geometry.computeVertexNormals();
  mesh(geometry);
  assert.deepEqual(writes.map(write => write.buffer), [vertex, index, vertex]);
  assert.deepEqual([...writes[2].values.slice(22, 30)], [
    0, 1, 1, 0, Math.fround(-Math.SQRT1_2), Math.fround(Math.SQRT1_2), 0, .5,
  ]);

  geometry.setIndex([2, 1, 0]);
  mesh(geometry);
  assert.equal(writes[3].buffer, index);
  assert.deepEqual([...writes[3].values], [2, 1, 0]);

  geometry.dispose();
  assert.ok(vertex.destroyed);
  assert.ok(index.destroyed);
  assert.notEqual(mesh(geometry).vertex, vertex);
});
