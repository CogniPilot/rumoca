import {tileTransition, tileChoice, tileFootprint, tileInterior, tileLaunch, tileProfile, tileQueue, tileTravel} from './generated/scene-projections.mjs';

// Keep the previous sample with the observed subject, independent of the camera.
export function groundTrack(project = tileTravel) {
  let prior;
  return (x, z, seconds) => {
    const last = prior ?? {x, z, seconds, leadX:0, leadZ:0};
    const {aheadX, aheadZ} = project(x, z, seconds, last.x, last.z, last.seconds, last.leadX, last.leadZ);
    prior = {x, z, seconds, leadX:aheadX-x, leadZ:aheadZ-z};
    return {x:aheadX, z:aheadZ};
  };
}

export function footprint(tile, x, z) {
  return tileFootprint(tile.minX, tile.maxX, tile.minZ, tile.maxZ, x, z);
}

export function launchTiles(map, [east, north, up], hasLayers) {
  const requests = [];
  for (const tile of map.tiles) {
    const {distance} = footprint(tile, east, -north);
    const patch = tileLaunch(distance, Number(!!map.streaming?.initialGround), Number(hasLayers),
      Number(!!tile.recipe && !tile.ground), Number(!!tile.interior), up, tile.minY ?? 0, tile.maxY ?? 0);
    if (patch.surface) requests.push({tile, level:'near'});
    if (patch.rooms) requests.push({tile, level:'interior'});
  }
  return requests;
}

// scene I/O is injected so the policy can run with any renderer.
export function streamTiles(tiles, {
  load, mount, release, blend, onError, now = ()=>performance.now()/1000,
  concurrency = -1, near = -1, far = -1, revision = tile=>tile.revision, initial = [], maxBytes = Infinity, bytes = ()=>0
}) {
  let used = 0;
  function dispose(item) {
    used -= item.bytes;
    release(item.payload);
  }
  const profile = tileProfile(near, far, 0, 0);
  const active = new Map(), interiors = new Map();
  for (const {tile, level, payload} of initial) {
    const layer = level === 'interior' ? interiors : active;
    const resident = {level, payload, bytes:bytes(payload)};
    used += resident.bytes;
    layer.set(tile.id, {tile, resident});
  }
  let busy = 0, closed = false, frame = 0;

  function finish(entry, request) {
    if (entry.pending !== request) return;
    entry.pending = undefined;
    busy--;
  }

  // A decoder can finish long after cancellation. Give the slot to its
  // replacement immediately and only release the stale payload on arrival.
  function cancel(entry) {
    const request = entry.pending;
    if (!request) return;
    finish(entry, request);
    request.controller.abort();
  }

  function retire(layer, entry) {
    cancel(entry);
    if (entry.resident) dispose(entry.resident);
    if (entry.old) dispose(entry.old);
    layer.delete(entry.tile.id);
  }

  // Count both meshes while blending. Never evict a nearer page just to
  // finish a speculative load. Defer that request until the view moves.
  function admit(entry, size) {
    if (size > maxBytes) return false;
    if (used + size <= maxBytes) return true;
    const victims = [...active.values()].filter(other => other !== entry &&
      other.resident && other.priority > entry.priority + 64);
    victims.sort((a,b)=>b.priority-a.priority);
    for (const victim of victims) {
      retire(active, victim);
      if (used + size <= maxBytes) return true;
    }
    return false;
  }

  function start({layer, tile, level, priority}) {
    // Only admitted requests and resident meshes contribute to hysteresis.
    const entry = layer.get(tile.id) ?? {tile};
    entry.priority = priority;
    layer.set(tile.id, entry);
    const controller = new AbortController();
    const request = {controller, level, revision:revision(tile)};
    entry.pending = request;
    busy++;
    Promise.resolve().then(() => {
      controller.signal.throwIfAborted();
      return load(tile, level, controller.signal);
    }).then(payload => {
      if (closed || controller.signal.aborted || entry.pending !== request) {
        release(payload);
        return;
      }
      const size = bytes(payload);
      if (!admit(entry, size)) {
        release(payload);
        entry.deferred = {level, size, priority:entry.priority};
        return;
      }
      try { mount(payload); }
      catch (error) { release(payload); throw error; }
      used += size;
      if (blend) {
        entry.old = entry.resident;
        entry.start = now();
        blend(payload, 0, 0);
      } else if (entry.resident) dispose(entry.resident);
      entry.resident = {level, payload, bytes:size, revision:request.revision};
    }).catch(error => {
      if (!controller.signal.aborted) {
        entry.retry = {level, at: tileQueue(frame, busy, concurrency).retryAt};
        onError?.(error, tile);
      }
    }).finally(() => finish(entry, request));
  }

  function update(x, z, cameraX = x, cameraZ = z, lookahead, view) {
    if (closed) return;
    frame++;
    const jobs = [];
    const seconds = blend && now();
    const present = new Set();
    function schedule(layer, tile, level, choice) {
      const entry = layer.get(tile.id);
      if (!choice.visible) {
        if (entry) retire(layer, entry);
        return;
      }
      if (entry) entry.priority = choice.priority;
      if (entry?.deferred) {
        const {level:blocked,size,priority} = entry.deferred;
        if (level===blocked && used+size>maxBytes && choice.priority+64>=priority) return;
        entry.deferred = undefined;
      }
      if (entry?.start !== undefined) {
        const {mix,done} = tileTransition(seconds - entry.start);
        blend(entry.resident.payload, 0, mix);
        if (entry.old) blend(entry.old.payload, mix, 1);
        if (!done) return;
        if (entry.old) dispose(entry.old);
        entry.old = entry.start = undefined;
      }
      const changed = entry?.resident?.level !== level ||
        (level === 'near' && entry.resident.revision !== revision(tile));
      const wanted = changed && (!view || view.visible(tile));
      const pending = entry?.pending ?? entry?.retry;
      if (pending) {
        if (wanted && pending.level === level && (entry.pending || frame < pending.at)) return;
        cancel(entry);
        entry.retry = undefined;
        if (!entry.resident) layer.delete(tile.id);
      }
      if (wanted) jobs.push({layer, tile, level, priority: choice.priority});
    }
    for (const tile of tiles) {
      present.add(tile.id);
      const entry = active.get(tile.id);
      const previous = entry?.pending ?? entry?.retry ?? entry?.resident;
      const focus = footprint(tile, x, z).distance;
      const camera = footprint(tile, cameraX, cameraZ).distance;
      let predicted = lookahead ? footprint(tile, lookahead.x, lookahead.z).distance : focus;
      if (lookahead?.corridor) {
        // Include the corridor between here and a distant predicted point.
        const dx=lookahead.x-x, dz=lookahead.z-z;
        const k=Math.max(0,Math.min(1,((tile.minX+tile.maxX-2*x)*dx+(tile.minZ+tile.maxZ-2*z)*dz)/
          Math.max(1,2*(dx*dx+dz*dz))));
        predicted=Math.min(predicted,footprint(tile,x+k*dx,z+k*dz).distance+k*220);
      }
      const choice = tileChoice(focus, camera, predicted, profile.nearRange, profile.farRange,
        Number(!!entry), Number(previous?.level === 'near'), Number(!!entry?.resident), Number(view?.high === true));
      schedule(active, tile, choice.detailed || (tile.near && tile.near === tile.far) ? 'near' : 'far', choice);
      if (tile.interior) {
        const rooms = tileInterior(camera, choice.detailed, Number(active.get(tile.id)?.resident?.level === 'near'),
          Number(interiors.has(tile.id)));
        schedule(interiors, tile, 'interior', rooms);
      }
    }
    for (const layer of [active, interiors]) {
      for (const entry of layer.values()) if (!present.has(entry.tile.id)) retire(layer, entry);
    }
    jobs.sort((a, b) => a.priority - b.priority);
    for (const job of jobs.slice(0, tileQueue(frame, busy, concurrency).slots)) start(job);
  }

  return {
    update,
    get residentBytes() { return used; },
    stats() {
      const totals = {near: 0, far: 0, loading: busy};
      for (const {resident} of active.values()) if (resident) totals[resident.level]++;
      for (const {resident} of interiors.values()) if (resident) totals.interior = (totals.interior ?? 0) + 1;
      return totals;
    },
    close() {
      closed = true;
      for (const layer of [active, interiors]) for (const entry of layer.values()) retire(layer, entry);
    },
  };
}
