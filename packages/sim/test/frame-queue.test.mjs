import assert from 'node:assert/strict';
import test from 'node:test';
import {frameQueue} from '../viewer/frame-queue.mjs';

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
  assert.equal(live.size, 0);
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
