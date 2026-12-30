// Usage: node packages/lab/check-jet-heat.mjs http://localhost:8080/sim/
import assert from 'node:assert/strict';
import {createRequire} from 'node:module';

async function measure() {
  const {mountJetHeat} = await import('./worlds/city/flight-heat.mjs');
  const T = await import('./vendor/three.module.mjs');
  const scene = new T.Scene(), body = new T.Group(), session = new AbortController();
  scene.add(body);
  const heat = mountJetHeat(body,session.signal);
  const volume = body.children[0];
  const deadline=performance.now()+15000;
  while (!volume.children.length) {
    if (performance.now()>deadline) throw Error('Jet heat failed to mount');
    await new Promise(requestAnimationFrame);
  }
  const renderer = new T.WebGLRenderer({logarithmicDepthBuffer:true});
  const gl = renderer.getContext();
  const camera = new T.PerspectiveCamera(48,1.6,.05,6000);
  // A contrasting grid exposes any repeated rows or columns at a capture edge.
  const pixels = new Uint8Array(64*64*4);
  for (let i=0; i<64*64; i++) pixels.set([i%64*4,(i>>6)*4,128,255],4*i);
  scene.background = new T.DataTexture(pixels,64,64);
  scene.background.needsUpdate = true;
  scene.background.wrapS = scene.background.wrapT = T.RepeatWrapping;
  scene.background.repeat.set(20,12);

  function draw(power) {
    const restore = heat(camera,.3,power);
    renderer.render(scene,camera);
    restore?.();
    const width=gl.drawingBufferWidth, height=gl.drawingBufferHeight;
    const data=new Uint8Array(width*height*4);
    gl.readPixels(0,0,width,height,gl.RGBA,gl.UNSIGNED_BYTE,data);
    return data;
  }
  function view(ratio, x, y, z) {
    renderer.setPixelRatio(ratio);
    renderer.setSize(800,500);
    camera.position.set(x,y,z);
    camera.lookAt(-14,1,0);
    const cold = draw(0), hot = draw(1);
    const {corner,extent} = volume.children[0].material.uniforms;
    const {x:left,y:bottom} = corner.value, {x:w,y:h} = extent.value;
    let inside=0, outside=0;
    for (let i=0; i<hot.length; i+=4) {
      if (cold[i]===hot[i] && cold[i+1]===hot[i+1]) continue;
      const px=i/4%gl.drawingBufferWidth-left;
      const py=Math.floor(i/4/gl.drawingBufferWidth)-bottom;
      if (px<0 || py<0 || px>=w || py>=h) outside++;
      else inside++;
    }
    return {ratio,x,y,z,left,bottom,w,h,inside,outside};
  }
  const results=[view(1,-14,1,11),view(2,-5,4,12),view(2,-28,3,5)];
  session.abort();
  scene.background.dispose();
  renderer.dispose();
  return {results,error:gl.getError()};
}

const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright-core');
const browser = await chromium.launch({
  executablePath:process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  args:(process.env.PLAYWRIGHT_CHROMIUM_ARGS ?? '').split(' ').filter(Boolean),
});
try {
  const page = await browser.newPage({reducedMotion:'reduce'});
  const entry = new URL('jet-heat-check.html?renderer=three',process.argv[2]);
  await page.route(entry.href, route=>route.fulfill({contentType:'text/html',body:'<!doctype html>'}));
  await page.goto(entry.href);
  const {results,error} = await page.evaluate(measure);
  console.table(results);
  assert.equal(error,0);
  for (const {inside,outside} of results) {
    assert.ok(inside>500, 'High power produces refraction within the capture');
    assert.equal(outside,0,'Refraction never stretches the edge of the cropped image');
  }
} finally {
  await browser.close();
}
