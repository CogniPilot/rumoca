// Frames handed to the GPU that it has not finished. A page that submits faster
// than the GPU draws shows its world ever later, and holds up every other page
// that shares the GPU. `ready()` says whether to submit another frame, without
// waiting; call `submitted()` after each one.
function counted({limit = 2, patience = 10000, clock = () => performance.now()}, {unfinished, drop}) {
  let waiting = [];
  return {
    ready() {
      // `patience`: a frame that never reports its end must not freeze the view.
      const now = clock();
      waiting = waiting.filter(({frame, since}) => {
        if (now - since < patience && unfinished(frame)) return true;
        drop?.(frame);
        return false;
      });
      return waiting.length < limit;
    },
    add(frame) { waiting.push({frame, since: clock()}); },
    clear() {
      for (const {frame} of waiting) drop?.(frame);
      waiting = [];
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
