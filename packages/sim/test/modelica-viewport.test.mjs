import assert from 'node:assert/strict';
import test from 'node:test';
import {openModelicaViewport} from '../viewer/modelica-viewport.mjs';

// A GPU that takes every command and says when a frame is finished only if told to.
async function fixture(t) {
  const finish = [], submitted = [];
  const recorder = answers => new Proxy({}, {get: (_, name) => name === 'then' ? undefined : answers[name] ?? (() => undefined)});
  const pass = recorder({});
  const queue = {
    writeBuffer() {}, submit: commands => submitted.push(commands),
    onSubmittedWorkDone: () => new Promise((resolve, reject) => finish.push({resolve, reject})),
  };
  const texture = {createView: () => ({}), destroy() {}};
  const device = recorder({
    queue, lost: new Promise(() => {}),
    createShaderModule: () => ({getCompilationInfo: async () => ({messages: []})}),
    createRenderPipelineAsync: async () => ({}),
    createBuffer: ({size}) => ({getMappedRange: () => new ArrayBuffer(size), unmap() {}, destroy() {}}),
    createTexture: () => texture,
    createCommandEncoder: () => ({beginRenderPass: () => pass, finish: () => ({})}),
  });
  const replace = (name, value) => {
    const before = Object.getOwnPropertyDescriptor(globalThis, name);
    Object.defineProperty(globalThis, name, {configurable: true, value});
    t.after(() => before ? Object.defineProperty(globalThis, name, before) : delete globalThis[name]);
  };
  replace('navigator', {gpu: {requestAdapter: async () => ({requestDevice: async () => device}), getPreferredCanvasFormat: () => 'rgba8unorm'}});
  replace('devicePixelRatio', 1);
  for (const [name, keys] of Object.entries({GPUShaderStage: ['VERTEX'], GPUTextureUsage: ['RENDER_ATTACHMENT'],
    GPUBufferUsage: ['STORAGE', 'COPY_DST', 'VERTEX', 'INDEX']})) replace(name, Object.fromEntries(keys.map((key, i) => [key, 1 << i])));
  const canvas = {clientWidth: 80, clientHeight: 60, getContext: () => ({configure() {}, getCurrentTexture: () => texture})};
  const viewport = await openModelicaViewport(canvas, '', [], new AbortController().signal);
  const draw = () => viewport.draw([0, 0, 0, 1, 0, 0, 0], [], [0, 0, 0]);
  return {canvas, draw, submitted, finish};
}

test('the viewport submits no third frame until the GPU finishes one', async t => {
  const {draw, submitted, finish} = await fixture(t);
  assert.deepEqual([draw(), draw(), draw(), draw()], [true, true, false, false]);
  assert.equal(submitted.length, 2);
  finish[0].resolve();
  await new Promise(setImmediate);
  assert.deepEqual([draw(), draw()], [true, false]);
  finish[1].reject(new Error('device lost'));
  await new Promise(setImmediate);
  assert.equal(draw(), true, 'a frame that fails is not waited for');
});

test('a resized viewport is drawn at once', async t => {
  const {canvas, draw} = await fixture(t);
  draw(); draw();
  assert.equal(draw(), false);
  canvas.clientWidth = 100;
  assert.equal(draw(), true);
});
