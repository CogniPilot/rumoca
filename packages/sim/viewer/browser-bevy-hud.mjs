// One Bevy event loop per document. World respawns attach a new host to it.
let backend;

function loadBevyHud() {
  backend ??= (async () => {
    const url = new URL('./assets/bevy-hud/bevy_hud.js', import.meta.url);
    const {default: initialize, start_hud, set_hud_status, take_hud_actions} = await import(url.href);
    await initialize();
    const panel = document.createElement('div');
    panel.id = 'bevyHud';
    const canvas = document.createElement('canvas');
    canvas.id = 'bevyHudCanvas';
    canvas.setAttribute('aria-label', 'Bevy simulation HUD');
    panel.append(canvas);
    document.body.append(panel);
    start_hud('#bevyHudCanvas');
    return {panel, set_hud_status, take_hud_actions};
  })().catch(error => { backend = undefined; throw error; });
  return backend;
}

export function mountBrowserBevyHud({select, address, signal, onAction}) {
  if (document.body.dataset.bevyHud !== 'true') return;
  select.closest('label').hidden = false;
  select.value = address.searchParams.get('gui') === 'bevy' ? 'bevy' : 'html';
  const title = document.querySelector('body > header h1');
  const readout = document.getElementById('readout');
  let hud, frame, status;
  const chosen = () => !signal.aborted && select.value === 'bevy';
  function sync() {
    frame = undefined;
    if (!chosen() || !hud) return;
    const next = [title.textContent, readout.textContent].join(' · ');
    if (status !== next) hud.set_hud_status(status = next);
    for (const action of hud.take_hud_actions()) onAction[action]?.();
    if (chosen()) frame = requestAnimationFrame(sync);
  }

  function show(bevy) {
    document.body.dataset.gui = bevy ? 'bevy' : 'html';
    if (hud) hud.panel.hidden = !bevy;
    if (!bevy && frame !== undefined) cancelAnimationFrame(frame);
    frame = undefined;
  }

  async function update() {
    if (!chosen()) return show(false);
    try {
      if (!navigator.gpu) throw new Error('WebGPU is unavailable');
      const result = await loadBevyHud();
      if (signal.aborted) return;
      hud = result;
      show(chosen());
      if (chosen()) sync();
    } catch (error) {
      if (signal.aborted) return;
      console.warn('Bevy HUD unavailable:', error);
      select.value = 'html';
      address.searchParams.set('gui', 'html');
      history.replaceState(history.state, '', address);
      show(false);
    }
  }

  select.addEventListener('change', () => {
    address.searchParams.set('gui', select.value);
    history.replaceState(history.state, '', address);
    void update();
  }, {signal});
  signal.addEventListener('abort', () => show(false), {once: true});
  void update();
}
