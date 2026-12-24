// Frames handed to the GPU that it has not finished. A page that submits faster
// than the GPU draws shows its world ever later, and holds up every other page
// that shares the GPU. `ready()` says whether to submit another frame, without
// waiting; call `submitted()` after each one.
export function frameQueue(gl, {limit = 2, patience = 10000, clock = () => performance.now()} = {}) {
  let waiting = [];
  function clear() {
    for (const {fence} of waiting) gl.deleteSync(fence);
    waiting = [];
  }
  // A lost context's fences never complete, and mean nothing to the restored one.
  for (const event of ['webglcontextlost', 'webglcontextrestored']) gl.canvas.addEventListener(event, clear);
  return {
    ready() {
      if (gl.isContextLost()) clear();
      // Every status but "not yet" ends the wait, failure included. So does
      // `patience`: a fence that never completes must not freeze the view.
      const now = clock();
      waiting = waiting.filter(({fence, since}) => {
        if (now - since < patience && gl.clientWaitSync(fence, 0, 0) === gl.TIMEOUT_EXPIRED) return true;
        gl.deleteSync(fence);
        return false;
      });
      return waiting.length < limit;
    },
    submitted() {
      const fence = gl.fenceSync(gl.SYNC_GPU_COMMANDS_COMPLETE, 0);
      // An unflushed fence might never complete.
      gl.flush();
      if (fence) waiting.push({fence, since: clock()});
    },
    clear,
  };
}
