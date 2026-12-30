import T from './vendor/three-browser.mjs';

// One antialiased disc shared by every point in the draw call.
export function flowParticleMaterial(options) {
  const canvas = document.createElement('canvas');
  canvas.width = canvas.height = 64;
  const ctx = canvas.getContext('2d');
  ctx.fillStyle = '#fff';
  ctx.beginPath();
  ctx.arc(32, 32, 31, 0, Math.PI * 2);
  ctx.fill();
  return new T.PointsMaterial({
    ...options, map: new T.CanvasTexture(canvas), transparent: true, depthWrite: false,
  });
}
