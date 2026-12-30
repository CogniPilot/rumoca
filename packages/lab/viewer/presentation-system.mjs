import {
  cameraSelection, cameraShortcut, cameraFramePair, cameraFrameBlend,
} from './generated/scene-projections.mjs';

// Model declarations bind to scene transforms before a world applies views.
export function bindCameraViews(cameras, anchors) {
  const views = new Map();
  for (const camera of cameras) {
    const anchor = anchors[camera.anchor], frame = anchors[camera.frame];
    if (anchor && frame) views.set(camera.id, {...camera, anchor, frame});
  }
  return views;
}

// Only the adapter knows which named mounts exist on this scene instance.
export function cameraChoice(views, current, terminal = false, prior) {
  const ids = [...views.keys()];
  const exterior = ids.findIndex(id => views.get(id).mode === 'orbit');
  const choice = cameraSelection(ids.length, ids.indexOf(current), 0, ids.indexOf(prior), Number(terminal), exterior);
  return {selected: ids[choice.selected], prior: ids[choice.saved],
    changed: !!choice.changed, canCycle: !!choice.canCycle};
}

export function addCameraOptions(menu, views, requested, {exclusive = false, signal} = {}) {
  if (exclusive) menu.replaceChildren();
  const options = [...views.values()].map(view => new Option(view.label, view.id));
  menu.append(...options);
  menu.value = cameraChoice(views, requested).selected ?? '';
  signal?.addEventListener('abort', () => options.forEach(option => option.remove()), {once: true});
}

export function cycleCameraOption(menu, views, direction = 1) {
  const available = [...views].filter(id =>
    [...menu.options].some(option => option.value === id && !option.hidden && !option.disabled));
  const choice = cameraSelection(available.length, available.indexOf(menu.value), direction, -1, 0, -1);
  if (!choice.canCycle) return false;
  menu.value = available[choice.selected];
  menu.dispatchEvent(new Event('change'));
  return true;
}

export function actionForKey(actions, code) {
  return actions?.find(action => action.keys.includes(code))?.id;
}

export function acceptsSceneKey(event) {
  const control = event.target?.closest?.('input, textarea, select, button, summary, [contenteditable], dialog');
  return !!cameraShortcut(
    Number(!!(event.ctrlKey || event.altKey || event.metaKey)), Number(!!control),
    Number(!!control?.closest?.('.session-controls, .session-dock')), Number(!!control?.closest?.('dialog')),
    Number(!!control?.matches?.('button, summary, input[type=range]')),
    Number(/^(Key[A-Z]|Digit[0-9])$/.test(event.code)),
  ).accepted;
}

// Wall timers can deliver two completed samples between successive camera draws.
// Keep one spare, with all its geometry and water from the same solver instant.
export function presentationQueue(clock = () => performance.timeOrigin + performance.now()) {
  let next, spare, previous, blend, due, duration;
  function clear() {
    const latest = spare ?? next;
    next = spare = previous = blend = due = undefined;
    return latest;
  }
  function pair(frame, prepare) {
    // Sample at most one committed step behind the solver. Preserve the
    // deadline across small arrival jitter but never extrapolate after a stall.
    const now = clock();
    const interval = cameraFramePair(previous?.time ?? frame.time, frame.time, now,
      frame.dispatchedAt ?? now, due ?? now, Number(due !== undefined));
    duration = interval.durationMs;
    blend = duration > 0 ? prepare(previous, frame) : undefined;
    due = blend ? interval.dueMs : undefined;
    previous = next = frame;
    spare = undefined;
  }
  function offer(frame, prepare) {
    if (prepare) return pair(frame, prepare);
    if (frame.time <= (spare ?? next)?.time) clear();
    if (!next) {
      next = frame;
      return;
    }
    if (spare) {
      // At a lower refresh rate, carry the sparse panel sample over the
      // discarded frame so gauges and control indications keep updating.
      for (const field of ['detail', 'motors', 'levels', 'gauges']) spare[field] ??= next[field];
      next = spare;
    }
    spare = frame;
  }
  function present(draw) {
    if (!next) return;
    if (blend) {
      const {interpolating, fraction} = cameraFrameBlend(duration, due, clock());
      if (interpolating) {
        draw(blend(fraction));
        return true;
      }
      blend = undefined;
    }
    const frame = next;
    next = spare;
    spare = undefined;
    draw(frame);
    return !!next;
  }
  return {offer, present, clear};
}
