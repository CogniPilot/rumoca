export function browserModelicaViewport(base, select, address, signal, {ocean = false, up = [0, 1, 0]} = {}) {
  if (document.body.dataset.modelicaRenderer !== 'true') return null;
  select.value = address.searchParams.get('renderer') === 'three' ? 'three' : 'modelica';
  select.closest('label').hidden = false;

  const canvas = document.createElement('canvas');
  canvas.style.cssText = 'position:fixed;inset:0;width:100%;height:100%;pointer-events:none';
  canvas.setAttribute('aria-hidden', 'true');
  const status = document.createElement('output');
  status.className = 'hud-panel renderer-status';
  status.setAttribute('aria-live', 'polite');
  base.after(canvas, status);

  let renderer, pending, error;
  const selected = () => select.value === 'modelica';
  function updateView() {
    base.style.opacity = selected() ? '0' : '';
    canvas.hidden = !selected() || !renderer;
    status.hidden = !selected() || Boolean(renderer);
    status.textContent = error ? 'Modelica renderer unavailable. Select Three.js in the renderer settings to continue.' :
      'Starting Modelica renderer…';
    document.body.dataset.renderer = !selected() ? 'three' : renderer ?
      (ocean ? 'modelica-ocean-webgpu' : 'modelica-webgpu') : (error ? 'modelica-error' : 'modelica-loading');
  }

  signal.addEventListener('abort', () => {
    canvas.remove();
    status.remove();
    base.style.opacity = '';
  }, {once: true});

  function fail(cause) {
    if (signal.aborted) return;
    console.warn('Modelica viewport unavailable:', cause);
    renderer = undefined;
    error = cause;
    updateView();
  }

  function selectRenderer() {
    if (!selected() || renderer || pending) return updateView();
    error = undefined;
    updateView();
    pending = import('./modelica-raster.mjs').then(({createModelicaRaster}) =>
      createModelicaRaster(canvas, {up, ocean, signal}),
    ).then(result => {
      if (signal.aborted) return;
      renderer = result;
      updateView();
      result.lost.then(({message}) => fail(message || 'WebGPU device lost'));
    }).catch(fail).finally(() => { pending = undefined; });
  }

  select.addEventListener('change', () => {
    address.searchParams.set('renderer', select.value);
    history.replaceState(history.state, '', address);
    selectRenderer();
  }, {signal});
  selectRenderer();

  const diagnosticRenderer = {render(scene, camera) { renderer.renderDiagnostics(scene, camera); }};
  return {
    get selected() { return selected(); },
    get diagnosticRenderer() { return renderer && !canvas.hidden ? diagnosticRenderer : null; },
    draw(scene, camera, frame) {
      if (!renderer || !selected()) return;
      renderer.resizePixels(base.width, base.height);
      renderer.render(scene, camera, frame);
    },
  };
}
