// Model declarations bind to scene transforms before a world applies views.
export function bindCameraViews(cameras, anchors) {
  const views = new Map();
  for (const camera of cameras) {
    const anchor = anchors[camera.anchor], frame = anchors[camera.frame];
    if (anchor && frame) views.set(camera.id, {...camera, anchor, frame});
  }
  return views;
}

export function addCameraOptions(menu, views, requested, {exclusive = false, signal} = {}) {
  if (exclusive) menu.replaceChildren();
  const options = [...views.values()].map(view => new Option(view.label, view.id));
  menu.append(...options);
  menu.value = views.has(requested) ? requested : options[0]?.value ?? '';
  signal?.addEventListener('abort', () => options.forEach(option => option.remove()), {once: true});
}

export function cycleCameraOption(menu, views) {
  const available = [...views].filter(id =>
    [...menu.options].some(option => option.value === id && !option.hidden && !option.disabled));
  if (available.length < 2) return false;
  menu.value = available[(available.indexOf(menu.value) + 1) % available.length];
  menu.dispatchEvent(new Event('change'));
  return true;
}

export function actionForKey(actions, code) {
  return actions?.find(action => action.keys.includes(code))?.id;
}

export function acceptsSceneKey(event) {
  return !event.ctrlKey && !event.altKey && !event.metaKey &&
    !event.target?.closest?.('input, textarea, select, button, [contenteditable], dialog');
}
