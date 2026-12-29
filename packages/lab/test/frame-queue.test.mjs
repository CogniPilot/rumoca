import assert from 'node:assert/strict';
import test from 'node:test';
import {deploymentProfile, frameQueue, numberedFrameQueue, resetHardware, saveMeasurements} from '../viewer/frame-queue.mjs';

function fixture() {
  const live = new Set(), canvas = new EventTarget();
  let now = 0, lost = false;
  const gl = {
    canvas, SYNC_GPU_COMMANDS_COMPLETE: 1, TIMEOUT_EXPIRED: 2, WAIT_FAILED: 3, CONDITION_SATISFIED: 4,
    isContextLost: () => lost,
    fenceSync() { if (lost) return null; const fence = {status: gl.TIMEOUT_EXPIRED}; live.add(fence); return fence; },
    clientWaitSync(fence, flags, timeout) {
      assert.equal(timeout, 0, 'asking never waits');
      assert.ok(live.has(fence), 'a deleted fence is not asked about');
      return fence.status;
    },
    deleteSync(fence) { assert.ok(live.delete(fence), 'each fence is deleted once'); },
    flush() {},
  };
  return {gl, live, queue: frameQueue(gl, {patience: 1000, clock: () => now}),
    finish(status = gl.CONDITION_SATISFIED) { [...live][0].status = status; },
    advance(ms) { now += ms; },
    lose() { lost = true; canvas.dispatchEvent(new Event('webglcontextlost')); },
    restore() { lost = false; canvas.dispatchEvent(new Event('webglcontextrestored')); }};
}

test('a GPU that keeps up is never held back', () => {
  const {queue, live, finish} = fixture();
  for (let frame = 0; frame < 100; frame++) {
    assert.ok(queue.ready());
    queue.submitted();
    if (frame) finish();
  }
  assert.ok(live.size <= 2);
});

test('two unfinished frames hold back a third until one finishes', () => {
  const {queue, live, finish} = fixture();
  queue.submitted();
  assert.ok(queue.ready());
  queue.submitted();
  assert.ok(!queue.ready());
  assert.ok(!queue.ready());
  finish();
  assert.ok(queue.ready());
  assert.equal(live.size, 1);
});

test('a fence that fails or never completes does not freeze the view', () => {
  const {gl, queue, live, finish, advance} = fixture();
  queue.submitted(); queue.submitted();
  finish(gl.WAIT_FAILED);
  assert.ok(queue.ready());
  queue.submitted();
  advance(999);
  assert.ok(!queue.ready());
  advance(1);
  assert.ok(queue.ready());
  queue.submitted();
  assert.ok(!queue.ready(), 'one frame joins the two that still wait');
  assert.equal(live.size, 3);
  finish();
  assert.ok(!queue.ready(), 'two wait again once one has finished');
  assert.equal(live.size, 2);
});

test('a GPU slower than the patience is not handed ever more frames', () => {
  const {queue, live, finish, advance} = fixture();
  let most = 0, submitted = 0;
  for (let ms = 0; ms < 100000; ms += 100) {
    if (ms && ms % 1500 === 0) finish();
    if (queue.ready()) { queue.submitted(); submitted++; }
    most = Math.max(most, live.size);
    advance(100);
  }
  assert.ok(most <= 3, most + ' frames waited');
  assert.ok(submitted >= 60, 'every finished frame makes room for another');
});

test('a lost context drops its fences, and drawing resumes when it is restored', () => {
  const {queue, live, lose, restore} = fixture();
  queue.submitted(); queue.submitted();
  assert.ok(!queue.ready());
  lose();
  assert.equal(live.size, 0);
  assert.ok(queue.ready());
  queue.submitted();
  assert.equal(live.size, 0);
  restore();
  assert.ok(queue.ready());
  queue.submitted();
  assert.equal(live.size, 1);
});

test('numbered frames wait for the renderer to finish them', () => {
  let finished = 0, now = 0;
  const queue = numberedFrameQueue(() => finished, {patience: 1000, clock: () => now});
  queue.submitted(1); queue.submitted(2);
  assert.ok(!queue.ready());
  finished = 1;
  assert.ok(queue.ready());
  queue.submitted(3);
  assert.ok(!queue.ready());
  finished = 3;
  queue.submitted(4);
  assert.ok(queue.ready(), 'one report covers every earlier frame');
  queue.submitted(5);
  now += 1000;
  assert.ok(queue.ready(), 'a frame that is never reported does not freeze the view');
});

test('deployment reuses measurements only for the current platform, CPU count and GPU',async t=>{
  const descriptor=Object.getOwnPropertyDescriptor(globalThis,'navigator');
  const host={runtime:'web',platform:'Linux',threads:32,adapter:'Test GPU'};
  const profile={host,processor:[{}],device:[{}]};
  let adapter={info:{description:host.adapter}};
  const browser={platform:host.platform,hardwareConcurrency:32,gpu:{requestAdapter:async()=>adapter}};
  Object.defineProperty(globalThis,'navigator',{configurable:true,value:browser});
  t.after(()=>{
    resetHardware();
    if(descriptor) Object.defineProperty(globalThis,'navigator',descriptor);
    else delete globalThis.navigator;
  });
  saveMeasurements(profile);
  assert.equal(await deploymentProfile(),profile);
  browser.hardwareConcurrency=16;
  assert.equal(await deploymentProfile(),undefined);
  browser.hardwareConcurrency=32;
  browser.platform='Different platform';
  assert.equal(await deploymentProfile(),undefined);
  browser.platform=host.platform;
  adapter={info:{description:'Other GPU'}};
  assert.equal(await deploymentProfile(),undefined);
  adapter=null;
  assert.equal(await deploymentProfile(),undefined);
  const cpu={...profile,host:{...host,adapter:''},device:[]};
  saveMeasurements(cpu);
  assert.equal(await deploymentProfile(),cpu);
});
