// The Ocean host owns the atmosphere, water, UI and input. The optional
// viewport shades the live above-water meshes with Rumoca's generated WGSL.
export function oceanModelicaViewport(base, select, url, signal) {
  if (document.body.dataset.modelicaRenderer !== 'true') return null;
  if (document.body.dataset.modelicaOcean === 'true') select.add(new Option('Modelica (standalone Ocean)', 'modelica-world'));
  const choice = url.searchParams.get('renderer') ?? 'modelica';
  const requested = Array.from(select.options).some(option => option.value === choice) ? choice : 'modelica';
  const standalone = requested === 'modelica-world';
  select.value = requested;
  select.closest('label').hidden = false;
  select.onchange = () => {
    const destination = new URL(location.href);
    destination.searchParams.set('renderer', select.value);
    location.assign(destination);
  };
  document.body.dataset.renderer = 'three';
  if (requested === 'three') return null;

  const canvas = document.createElement('canvas');
  canvas.style.cssText = 'position:fixed;inset:0;width:100%;height:100%;pointer-events:none';
  canvas.setAttribute('aria-hidden', 'true');
  base.after(canvas);
  let renderer;
  function fallback(error) {
    if (signal.aborted) return;
    console.warn('Modelica viewport unavailable:', error);
    renderer = undefined;
    document.body.dataset.renderer = 'three';
    select.value = 'three';
    canvas.remove();
  }

  import('./modelica-raster.mjs').then(({createModelicaRaster}) =>
    createModelicaRaster(canvas, {overlay: !standalone, up: [0, 0, 1], ocean: standalone, signal}),
  ).then(result => {
    if (signal.aborted) return;
    renderer = result;
    document.body.dataset.renderer = standalone ? 'modelica-ocean-webgpu' : 'modelica-webgpu';
    result.lost.then(({message}) => fallback(message));
  }).catch(fallback);
  signal.addEventListener('abort', () => canvas.remove(), {once: true});

  const diagnosticRenderer = {render(scene, camera) { renderer.renderDiagnostics(scene, camera); }};
  return {
    get diagnosticRenderer() { return renderer && !canvas.hidden ? diagnosticRenderer : null; },
    get standalone() { return standalone && Boolean(renderer); },
    draw(scene, camera, visible, aboveWater, tide, sun, waveTime, ...roots) {
      if (!renderer) return;
      canvas.hidden = !visible || !aboveWater;
      if (canvas.hidden) return;
      renderer.resizePixels(base.width, base.height);
      renderer.renderMeshes(standalone ? [scene] : roots, camera, {tide, sun, waveTime});
    },
  };
}
