const preferenceKey = 'ocean-crt-filter';

export function mountCrtFilter(control, overlay, {preference, signal} = {}) {
  let saved = false;
  try { saved = localStorage.getItem(preferenceKey) === 'on'; } catch {}
  control.checked = typeof preference === 'boolean' ? preference : saved;
  overlay.hidden = !control.checked;
  control.addEventListener('change', () => {
    overlay.hidden = !control.checked;
    try { localStorage.setItem(preferenceKey, control.checked ? 'on' : 'off'); } catch {}
  }, {signal});
}
