import {bevyModule} from './bevy-module.mjs';
// The card, its accessible controls and instrument layout are shared by both HUDs.
// Paint the same title and telemetry with Bevy in the bounds reserved by the host.
import {guardedFrame, showPageError} from './frame-errors.mjs';

let backend;
async function loadHud(header) {
  const url = new URL('./assets/bevy-hud/bevy_hud.js', import.meta.url);
  const api = await bevyModule(url);
  if (!api.set_hud_labels) throw Error('Rebuild the Bevy HUD for this viewer.');
  const panel = document.createElement('div');
  panel.id = 'bevyHud';
  panel.setAttribute('aria-hidden', 'true');
  panel.inert = true;
  const canvas = document.createElement('canvas');
  canvas.id = 'bevyHudCanvas';
  panel.append(canvas);
  header.append(panel);
  try {
    api.start_hud('#bevyHudCanvas');
    canvas.tabIndex = -1;
    return {panel, api};
  } catch (error) {
    panel.remove();
    throw error;
  }
}

function instrumentLabels(header, panel) {
  const origin = panel.getBoundingClientRect();
  const labels = [];
  for (const element of header.querySelectorAll('h1, #hudReadouts > output, #hudCompactReadout')) {
    // Nested spans can carry independent colors or icons. Keep their native markup.
    if (element.children.length || !element.textContent.trim()) continue;
    const rect = element.getBoundingClientRect();
    if (!rect.width || !rect.height) continue;
    const style = getComputedStyle(element);
    const size = parseFloat(style.fontSize);
    labels.push({element, row: {
      text: element.textContent.trim(), x: rect.x-origin.x, y: rect.y-origin.y,
      width: rect.width+1, size, leading: parseFloat(style.lineHeight) || size*1.2,
      color: style.color.match(/\d+/g).slice(0,3).map(Number), title: element.tagName === 'H1',
    }});
  }
  return labels;
}

export function mountBrowserBevyHud({select, address, signal}) {
  if (document.body.dataset.bevyHud !== 'true') return;
  select.closest('label').hidden = false;
  select.value = address.searchParams.get('gui') === 'bevy' ? 'bevy' : 'html';
  const header = document.querySelector('body > header');
  let hud, frame, lastTime = -Infinity, previous;
  const chosen = () => !signal.aborted && select.value === 'bevy';
  function restore() {
    cancelAnimationFrame(frame);
    previous = undefined;
    lastTime = -Infinity;
    document.body.dataset.gui = 'html';
    header.querySelectorAll('[data-bevy-label]').forEach(el => el.removeAttribute('data-bevy-label'));
    if (hud) hud.panel.hidden = true;
  }
  function sync(time) {
    if (!chosen()) return;
    if (time-lastTime >= 80) {
      lastTime = time;
      const labels = instrumentLabels(header, hud.panel);
      const serialized = JSON.stringify(labels.map(label => label.row));
      if (serialized !== previous) {
        hud.api.set_hud_labels(serialized);
        previous = serialized;
      }
      if (hud.api.hud_ready()) {
        const active = new Set(labels.map(label => label.element));
        for (const el of header.querySelectorAll('[data-bevy-label]')) {
          if (!active.has(el)) el.removeAttribute('data-bevy-label');
        }
        for (const el of active) el.setAttribute('data-bevy-label','');
        document.body.dataset.gui = 'bevy';
      }
    }
    frame = requestAnimationFrame(next);
  }
  let next;
  // The HTML display goes on without this one.
  function useHtml() {
    select.value = 'html';
    address.searchParams.set('gui', 'html');
    history.replaceState(history.state, '', address);
    restore();
  }
  async function update() {
    restore();
    if (!chosen()) return;
    try {
      if (!backend && !await navigator.gpu?.requestAdapter()) throw Error('WebGPU is unavailable');
      backend ??= loadHud(header).catch(error => { backend = undefined; throw error; });
      hud = await backend;
      if (!chosen()) return;
      hud.panel.hidden = false;
      cancelAnimationFrame(frame);
      next = guardedFrame(sync, error => {
        useHtml();
        showPageError(error, {title: 'The Bevy display stopped', part: true});
      });
      sync(performance.now());
    } catch (error) {
      if (!chosen()) return;
      console.warn('Bevy HUD unavailable:', error);
      useHtml();
    }
  }
  select.addEventListener('change', () => {
    address.searchParams.set('gui', select.value);
    history.replaceState(history.state, '', address);
    void update();
  }, {signal});
  signal.addEventListener('abort', restore, {once:true});
  void update();
}
