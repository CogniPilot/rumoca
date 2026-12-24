export function createBrowserViewport(base, select, address, signal, {
  ocean = false, up = [0, 1, 0], modelicaAvailable = document.body.dataset.modelicaRenderer === 'true',
  rayAvailable = ocean && document.body.dataset.modelicaRay === 'true',
} = {}) {
  const bevyAvailable = document.body.dataset.bevyHud === 'true';
  if (!modelicaAvailable && !bevyAvailable) return null;
  const modelicaOption = select.querySelector('option[value=modelica]');
  modelicaOption.disabled = !modelicaAvailable;
  const label = select.closest('label');
  label.hidden = !modelicaAvailable;

  const canvas = document.createElement('canvas');
  canvas.style.cssText = 'position:fixed;inset:0;width:100%;height:100%;pointer-events:none';
  canvas.setAttribute('aria-hidden', 'true');
  const rayCanvas = rayAvailable ? canvas.cloneNode() : null;
  const method = rayAvailable ? document.getElementById('sceneRenderingMethod') : null;
  if (method) method.value = address.searchParams.get('method') === 'ray' ? 'ray' : 'raster';
  const status = document.createElement('output');
  status.className = 'hud-panel renderer-status';
  status.setAttribute('aria-live', 'polite');
  base.after(canvas, status);
  if (rayCanvas) canvas.after(rayCanvas);

  const engines = {
    modelica: {name: 'Modelica', dataset: ocean ? 'modelica-ocean-webgpu' : 'modelica-webgpu'},
    ray: {name: 'Modelica ray tracing', dataset: 'modelica-ocean-ray'},
    bevy: {name: 'Bevy', dataset: 'bevy-webgpu'},
  };
  const selection = () => select.value === 'modelica' && method?.value === 'ray' ? 'ray' : select.value;
  const selected = () => engines[selection()];
  const activeBackend = () => selected() && !selected().error ? select.value : 'three';
  const isPresented = entry => Boolean(entry?.renderer && (entry.renderer.presented ?? true));
  let presented;
  const requested = address.searchParams.get('renderer');
  const addBevy = () => {
    if (!select.querySelector('option[value=bevy]')) select.add(new Option('Bevy', 'bevy'));
    label.hidden = false;
  };
  if (requested === 'bevy' && bevyAvailable) addBevy();
  select.value = requested === 'bevy' && bevyAvailable ? 'bevy' : requested === 'three' || !modelicaAvailable ? 'three' : 'modelica';

  function updateView() {
    const entry = selected();
    presented = isPresented(entry);
    base.style.opacity = presented ? '0' : '';
    canvas.hidden = entry !== engines.modelica || !presented;
    if (rayCanvas) rayCanvas.hidden = entry !== engines.ray || !presented;
    if (method) method.closest('label').hidden = select.value !== 'modelica';
    engines.bevy.renderer?.setVisible(entry === engines.bevy);
    status.hidden = !entry || presented;
    status.textContent = entry?.error ? entry.name + ' renderer unavailable. Showing Three.js.' :
      entry && !presented ? 'Starting ' + entry.name + ' renderer…' : '';
    if (!entry) document.body.dataset.renderer = 'three';
    else if (!presented) document.body.dataset.renderer = select.value + (entry.error ? '-error' : '-loading');
    else document.body.dataset.renderer = entry.dataset;
  }

  signal.addEventListener('abort', () => {
    canvas.remove();
    rayCanvas?.remove();
    status.remove();
    base.style.opacity = '';
  }, {once: true});

  function fail(entry, cause) {
    if (signal.aborted) return;
    console.warn(entry.name + ' viewport unavailable:', cause);
    entry.renderer?.setVisible?.(false);
    entry.renderer = undefined;
    entry.error = cause;
    updateView();
  }

  const open = {
    modelica: () => import('./modelica-raster.mjs').then(({createModelicaRaster}) =>
      createModelicaRaster(canvas, {up, ocean, signal, sampleCount: ocean && address.searchParams.get('msaa') !== '0' ? 4 : 1})),
    ray: () => import('./modelica-rays.mjs').then(({createModelicaRayViewport}) =>
      createModelicaRayViewport(rayCanvas, signal)),
    bevy: () => import('./browser-bevy-viewport.mjs').then(({createBrowserBevyViewport}) => createBrowserBevyViewport(base, signal)),
  };
  function selectRenderer() {
    const entry = selected();
    if (!entry || entry.renderer || entry.pending) return updateView();
    entry.error = undefined;
    updateView();
    entry.pending = open[selection()]().then(result => {
      if (signal.aborted) return;
      entry.renderer = result;
      updateView();
      result.lost?.then(({message}) => fail(entry, message || 'WebGPU device lost'));
    }).catch(cause => fail(entry, cause)).finally(() => { entry.pending = undefined; });
  }

  select.addEventListener('change', () => {
    address.searchParams.set('renderer', select.value);
    history.replaceState(history.state, '', address);
    selectRenderer();
  }, {signal});
  method?.addEventListener('change', () => {
    address.searchParams.set('method', method.value);
    history.replaceState(history.state, '', address);
    selectRenderer();
  }, {signal});
  if (bevyAvailable && requested !== 'bevy') {
    void import('./browser-bevy-viewport.mjs').then(({bevyViewportAvailable}) =>
      bevyViewportAvailable(signal)).then(available => {
      if (available && !signal.aborted) addBevy();
    }).catch(() => {});
  }
  selectRenderer();

  const diagnosticRenderer = {render(scene, camera) { selected()?.renderer?.renderDiagnostics?.(scene, camera); }};
  return {
    get backend() { return activeBackend(); },
    get selected() { return activeBackend() !== 'three'; },
    get presented() { return presented; },
    get renderSize() {
      if (!presented) return null;
      return selection() === 'ray' ? rayCanvas : selection() === 'modelica' ? canvas : null;
    },
    get label() { return selected()?.name; },
    async ready() {
      const entry = selected();
      await entry?.pending;
      signal.throwIfAborted();
    },
    get diagnosticRenderer() { return selected()?.renderer?.renderDiagnostics ? diagnosticRenderer : null; },
    draw(scene, camera, frame) {
      const entry = selected();
      if (!entry?.renderer) return;
      if (entry === engines.ray) entry.renderer.resizePixels(base.clientWidth, base.clientHeight, frame?.quality);
      else entry.renderer.resizePixels(base.width, base.height);
      entry.renderer.render(scene, camera, frame);
      if (presented !== isPresented(entry)) updateView();
    },
  };
}
