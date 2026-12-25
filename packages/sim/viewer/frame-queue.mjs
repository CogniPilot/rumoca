// Frames handed to the GPU that it has not finished. A page that submits faster
// than the GPU draws shows its world ever later, and holds up every other page
// that shares the GPU. `ready()` says whether to submit another frame, without
// waiting; call `submitted()` after each one.
function counted({limit = 2, patience = 10000, clock = () => performance.now()}, {unfinished, drop}) {
  let waiting = [], extra = 0, progress = 0;
  return {
    ready() {
      // Frames finish in the order they were handed over.
      const now = clock(), first = waiting.findIndex(unfinished);
      const finished = waiting.splice(0, first < 0 ? waiting.length : first);
      if (finished.length) {
        for (const frame of finished) drop?.(frame);
        extra = 0;
        progress = now;
      }
      // `patience`: a frame that never reports its end must not freeze the view, so
      // one more may join after each such wait. The others stay counted: a GPU that
      // is only slow still has them all to draw.
      if (waiting.length >= limit + extra && now - progress >= patience) {
        extra++;
        progress = now;
      }
      return waiting.length < limit + extra;
    },
    add(frame) {
      if (!waiting.length) progress = clock();
      waiting.push(frame);
    },
    clear() {
      for (const frame of waiting) drop?.(frame);
      waiting = [];
      extra = 0;
    },
  };
}

/** The unfinished frames of a WebGL context. */
export function frameQueue(gl, options = {}) {
  const frames = counted(options, {
    // Every status but "not yet" ends the wait, failure included.
    unfinished: fence => gl.clientWaitSync(fence, 0, 0) === gl.TIMEOUT_EXPIRED,
    drop: fence => gl.deleteSync(fence),
  });
  // A lost context's fences never complete, and mean nothing to the restored one.
  for (const event of ['webglcontextlost', 'webglcontextrestored']) gl.canvas.addEventListener(event, frames.clear);
  return {
    ready() {
      if (gl.isContextLost()) frames.clear();
      return frames.ready();
    },
    submitted() {
      const fence = gl.fenceSync(gl.SYNC_GPU_COMMANDS_COMPLETE, 0);
      // An unflushed fence might never complete.
      gl.flush();
      if (fence) frames.add(fence);
    },
    clear: frames.clear,
  };
}

/** The unfinished frames of a WebGPU queue, which reports the end of each itself. */
export function gpuFrameQueue(queue, options = {}) {
  const frames = counted(options, {unfinished: frame => !frame.ended});
  return {
    ready: frames.ready,
    submitted() {
      const frame = {ended: false}, end = () => { frame.ended = true; };
      frames.add(frame);
      queue.onSubmittedWorkDone().then(end, end);
    },
    clear: frames.clear,
  };
}

/** The unfinished frames of a renderer that numbers them, and says which it finished last. */
export function numberedFrameQueue(finished, options = {}) {
  const frames = counted(options, {unfinished: frame => frame > finished()});
  return {ready: frames.ready, submitted: frames.add, clear: frames.clear};
}
