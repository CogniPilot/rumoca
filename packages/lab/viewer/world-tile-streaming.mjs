import {tileChoice, tileFootprint, tileProfile, tileQueue} from './generated/scene-projections.mjs';

export function footprint(tile, x, z) {
  return tileFootprint(tile.minX, tile.maxX, tile.minZ, tile.maxZ, x, z);
}

// scene I/O is injected so the policy can run with any renderer.
export function streamTiles(tiles, {load, mount, release, concurrency = -1, near = -1, far = -1, initial = []}) {
  const profile = tileProfile(near, far, 0, 0);
  const active = new Map(initial.map(({tile,level,payload}) =>
    [tile.id,{tile,level,resident:{level,payload},retryAt:0}]));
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
      if (!controller.signal.aborted) entry.retryAt = tileQueue(frame, busy, concurrency).retryAt;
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
      const focus = footprint(tile, x, z).distance;
      const camera = footprint(tile, cameraX, cameraZ).distance;
      const predicted = lookahead ? footprint(tile, lookahead.x, lookahead.z).distance : focus;
      const choice = tileChoice(focus, camera, predicted, profile.nearRange, profile.farRange,
        Number(!!entry), Number(entry?.level === 'near'), Number(!!entry?.resident), Number(view?.high === true));
      if (!choice.visible) {
        if (entry) retire(entry);
        continue;
      }
      if (!entry) {
        entry = {tile, retryAt: 0};
        active.set(tile.id, entry);
      }
      entry.level = choice.detailed ? 'near' : 'far';
      if (!entry.pending && entry.resident?.level !== entry.level && frame >= entry.retryAt && (!view || view.visible(tile))) {
        jobs.push({entry, priority: choice.priority});
      }
    }
    jobs.sort((a, b) => a.priority - b.priority);
    for (const {entry} of jobs.slice(0, tileQueue(frame, busy, concurrency).slots)) start(entry);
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
