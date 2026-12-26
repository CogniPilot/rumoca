import {rendererMenu, setRenderer} from './renderer-choice.mjs';

export function createBrowserViewport(base, select, address, signal, {
  ocean = false, up = [0, 1, 0], preferThree = false,
} = {}) {
  const modelicaDefault = document.body.dataset[ocean ? 'modelicaOcean' : 'modelicaRenderer'] === 'true';
  rendererMenu(select, address, !preferThree && modelicaDefault ? 'modelica' : 'three');
  select.closest('label').hidden = false;

  const canvas = document.createElement('canvas');
  canvas.style.cssText = 'position:fixed;inset:0;width:100%;height:100%;pointer-events:none';
  canvas.setAttribute('aria-hidden', 'true');
  const rayCanvas = canvas.cloneNode();
  const status = document.createElement('output');
  status.className = 'hud-panel renderer-status';
  status.setAttribute('aria-live', 'polite');
  base.after(canvas, status);
  canvas.after(rayCanvas);

  const engines = {
    modelica: {name: 'Modelica', dataset: ocean ? 'modelica-ocean-webgpu' : 'modelica-webgpu'},
    ray: {name: 'Modelica ray tracing', dataset: ocean ? 'modelica-ocean-ray' : 'modelica-ray'},
    bevy: {name: 'Bevy', dataset: 'bevy-webgpu'},
  };
  const selected = () => engines[select.value];
  const activeBackend = () => {
    if (!selected() || selected().error) return 'three';
    return select.value === 'ray' ? 'modelica' : select.value;
  };
  const isPresented = entry => Boolean(entry?.renderer && (entry.renderer.presented ?? true));
  let presented;
  function updateView() {
    const entry = selected();
    presented = isPresented(entry);
    base.style.opacity = presented ? '0' : '';
    canvas.hidden = entry !== engines.modelica || !presented;
    rayCanvas.hidden = entry !== engines.ray || !presented;
    engines.bevy.renderer?.setVisible(entry === engines.bevy);
    status.hidden = !entry || presented;
    status.textContent = entry?.error ? entry.name + (navigator.gpu ? ' renderer unavailable.' : ' needs WebGPU.') + ' Showing Three.js.' :
      entry && !presented ? 'Starting ' + entry.name + ' renderer…' : '';
    if (!entry) document.body.dataset.renderer = 'three';
    else if (!presented) document.body.dataset.renderer = select.value + (entry.error ? '-error' : '-loading');
    else document.body.dataset.renderer = entry.dataset;
  }

  signal.addEventListener('abort', () => {
    canvas.remove();
    rayCanvas.remove();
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
      createModelicaRayViewport(rayCanvas, signal, {ocean})),
    bevy: () => import('./browser-bevy-viewport.mjs').then(({createBrowserBevyViewport}) => createBrowserBevyViewport(base, signal)),
  };
  function selectRenderer() {
    const entry = selected();
    if (!entry || entry.renderer || entry.pending) return updateView();
    entry.error = undefined;
    updateView();
    if (!navigator.gpu) {
      fail(entry, 'This browser does not expose WebGPU.');
      return;
    }
    entry.pending = open[select.value]().then(result => {
      if (signal.aborted) return;
      entry.renderer = result;
      updateView();
      result.lost?.then(({message}) => fail(entry, message || 'WebGPU device lost'));
    }).catch(cause => fail(entry, cause)).finally(() => { entry.pending = undefined; });
  }

  select.addEventListener('change', () => {
    setRenderer(address, select.value);
    history.replaceState(history.state, '', address);
    selectRenderer();
  }, {signal});
  selectRenderer();

  const diagnosticRenderer = {render(scene, camera) { selected()?.renderer?.renderDiagnostics?.(scene, camera); }};
  return {
    get backend() { return activeBackend(); },
    get selected() { return activeBackend() !== 'three'; },
    get presented() { return presented; },
    get renderSize() {
      if (!presented) return null;
      return select.value === 'ray' ? rayCanvas : select.value === 'modelica' ? canvas : null;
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
      try {
        if (entry === engines.ray) entry.renderer.resizePixels(base.clientWidth, base.clientHeight, frame?.quality);
        else entry.renderer.resizePixels(base.width, base.height);
        entry.renderer.render(scene, camera, frame);
        if (presented !== isPresented(entry)) updateView();
      } catch (error) {
        fail(entry, error);
      }
    },
  };
}
