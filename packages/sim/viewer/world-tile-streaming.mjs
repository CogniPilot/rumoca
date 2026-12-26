const distanceToTile = (tile, x, z) => Math.hypot(
  Math.max(tile.minX - x, 0, x - tile.maxX),
  Math.max(tile.minZ - z, 0, z - tile.maxZ)
);

// scene I/O is injected so the policy can run with any renderer.
export function streamTiles(tiles, {load, mount, release, concurrency = 4, near = 198, far = 630}) {
  const active = new Map();
  let busy = 0, closed = false, frame = 0;

  function retire(entry) {
    entry.pending?.controller.abort();
    if (entry.resident) release(entry.resident.payload);
    active.delete(entry.tile.id);
  }

  function start(entry) {
    const controller = new AbortController();
    const request = {controller, level: entry.level};
    entry.pending = request;
    busy++;
    Promise.resolve().then(() => load(entry.tile, request.level, controller.signal)).then(payload => {
      if (closed || controller.signal.aborted || entry.pending !== request || active.get(entry.tile.id) !== entry) {
        release(payload);
        return;
      }
      mount(payload);
      if (entry.resident) release(entry.resident.payload);
      entry.resident = {level: request.level, payload};
      entry.retryAt = 0;
    }).catch(() => {
      if (!controller.signal.aborted) entry.retryAt = frame + 20;
    }).finally(() => {
      if (entry.pending === request) entry.pending = undefined;
      busy--;
    });
  }

  function update(x, z, cameraX = x, cameraZ = z, lookahead, view) {
    if (closed) return;
    frame++;
    const jobs = [];
    for (const tile of tiles) {
      let entry = active.get(tile.id);
      const distance = distanceToTile(tile, x, z);
      const cameraDistance = distanceToTile(tile, cameraX, cameraZ);
      const predictedDistance = lookahead ? distanceToTile(tile, lookahead.x, lookahead.z) : Infinity;
      // Different thresholds in each direction avoid rapid swaps at the boundary.
      const range = far + (entry ? 95 : 0);
      const visible = Math.min(distance, cameraDistance, predictedDistance) <= range;
      if (!visible) {
        if (entry) retire(entry);
        continue;
      }
      if (!entry) {
        entry = {tile, level: 'far', retryAt: 0};
        active.set(tile.id, entry);
      }
      const detailRange = near + (entry.level === 'near' ? 67 : 0);
      entry.level = view?.high !== true && Math.min(distance, cameraDistance + 45, predictedDistance + 55) <= detailRange ? 'near' : 'far';
      if (!entry.pending && entry.resident?.level !== entry.level && frame >= entry.retryAt && (!view || view.visible(tile))) {
        const viewDistance = Math.min(distance, cameraDistance);
        const travelPriority = viewDistance <= range ? predictedDistance + 125 : predictedDistance + 725;
        const priority = Math.min(distance, cameraDistance + 25, travelPriority) + (entry.resident ? 30 : 0);
        jobs.push({entry, priority});
      }
    }
    jobs.sort((a, b) => a.priority - b.priority);
    for (const {entry} of jobs.slice(0, Math.max(0, concurrency - busy))) start(entry);
  }

  return {
    update,
    stats() {
      const totals = {near: 0, far: 0, loading: busy};
      for (const {resident} of active.values()) if (resident) totals[resident.level]++;
      return totals;
    },
    close() {
      closed = true;
      for (const entry of active.values()) retire(entry);
    },
  };
}
