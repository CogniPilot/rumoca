// The Ocean host owns the atmosphere, water, UI and input. The optional
// viewport shades the live above-water meshes with Rumoca's generated WGSL.
export function oceanModelicaViewport(base, select, url, signal) {
  if (document.body.dataset.modelicaRenderer !== 'true') return null;
  const requested = url.searchParams.get('renderer') ?? 'modelica';
  select.value = requested;
  select.closest('label').hidden = false;
  select.onchange = () => {
    const destination = new URL(location.href);
    destination.searchParams.set('renderer', select.value);
    location.assign(destination);
  };
  document.body.dataset.renderer = 'three';
  if (requested !== 'modelica') return null;

  const canvas = document.createElement('canvas');
  canvas.style.cssText = 'position:fixed;inset:0;width:100%;height:100%;pointer-events:none';
  canvas.setAttribute('aria-hidden', 'true');
  base.after(canvas);
  let renderer;
  import('./modelica-raster.mjs').then(({createModelicaRaster}) =>
    createModelicaRaster(canvas, {overlay: true, up: [0, 0, 1], signal}),
  ).then(result => {
    if (signal.aborted) return;
    renderer = result;
    document.body.dataset.renderer = 'modelica-webgpu';
  }).catch(error => {
    if (signal.aborted) return;
    console.warn('Modelica viewport unavailable:', error);
    select.value = 'three';
    canvas.remove();
  });
  signal.addEventListener('abort', () => canvas.remove(), {once: true});

  return {
    draw(camera, aboveWater, tide, sun, ...roots) {
      if (!renderer) return;
      canvas.hidden = !aboveWater;
      if (!aboveWater) return;
      renderer.resizePixels(base.width, base.height);
      renderer.renderMeshes(roots, camera, {tide, sun});
    },
  };
}
