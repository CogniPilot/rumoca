// Usage: node packages/lab/check-tree-motion.mjs http://localhost:8080/sim/
import assert from 'node:assert/strict';
import {createRequire} from 'node:module';

async function measure() {
  const T = await import('./vendor/three.module.mjs');
  const {bindTreeMotion} = await import('./generated/earth-materials.mjs');
  const renderer = new T.WebGLRenderer({alpha:true, antialias:false});
  const gl = renderer.getContext();
  const scene = new T.Scene(), camera = new T.OrthographicCamera(-1,1,1,-1,.1,10);
  camera.position.z = 4;
  const uniforms = {
    treeTime:{value:1.3}, treeWind:{value:new T.Vector2()}, treeEye:{value:new T.Vector3()},
    treeDetail:{value:0}, treeMotion:{value:1},
  };
  const panel = new T.InstancedMesh(new T.PlaneGeometry(2,2), new T.MeshBasicMaterial(), 1);
  const depth = new T.MeshDepthMaterial();
  panel.material.onBeforeCompile = depth.onBeforeCompile = shader => bindTreeMotion(shader, uniforms);
  panel.frustumCulled = false;
  scene.add(panel);

  function draw(range, detail) {
    uniforms.treeEye.value.x = range;
    uniforms.treeDetail.value = detail;
    renderer.render(scene, camera);
    const width = gl.drawingBufferWidth;
    const pixels = new Uint8Array(width * 4 * 4);
    gl.readPixels(0, 0, width, 4, gl.RGBA, gl.UNSIGNED_BYTE, pixels);
    return Array.from(pixels.filter((_, i) => i % 4 === 3), a => Number(a > 0));
  }

  // One full period of the ordered mask, including both endpoints.
  renderer.setSize(4,4);
  function masks(material) {
    scene.overrideMaterial = material;
    return Array.from({length:17}, (_,i) => {
      const range = 50 + i * 30 / 16;
      return [draw(range,1),draw(range,-1)];
    });
  }
  const colour = masks(null), shadow = masks(depth);

  // Observe a horizontal strip of an eight-metre tree at several heights.
  // Move the uniform eye independently of the camera to isolate deformation.
  renderer.setSize(1024,4);
  panel.geometry.dispose();
  panel.geometry = new T.PlaneGeometry(.08,.002);
  panel.setMatrixAt(0,new T.Matrix4().makeScale(1,8,1));
  panel.instanceMatrix.needsUpdate = true;
  uniforms.treeWind.value.set(8,4);
  camera.top = .005;
  camera.bottom = -.005;
  camera.updateProjectionMatrix();
  let previousHeight = 0;
  function displacement(range, height, role=1, detail=1) {
    panel.geometry.translate(0,height-previousHeight,0);
    previousHeight = height;
    camera.position.y = height * 8;
    uniforms.treeMotion.value = role;
    const row = draw(range,detail).slice(0,1024);
    if (!row.includes(1)) throw new Error('Missing wind sample');
    return (row.indexOf(1) + row.lastIndexOf(1) + 1) / 1024 - 1;
  }
  function motion(material) {
    scene.overrideMaterial = material;
    return [displacement(10,0), displacement(10,.5), displacement(10,1), displacement(40,1),
      displacement(50,1), displacement(90,1,1,-1), displacement(10,1,2)];
  }
  const offsets = motion(null), shadowOffsets = motion(depth);
  scene.overrideMaterial = null;
  function sample(wind,time) {
    uniforms.treeTime.value=time;
    uniforms.treeWind.value.set(wind,0);
    return [displacement(10,1),displacement(90,1,2,-1)];
  }
  const frames=[sample(0,0),sample(3,1),sample(14,1),sample(14,2),sample(14,1)];
  const error = gl.getError();
  panel.geometry.dispose();
  panel.material.dispose();
  depth.dispose();
  renderer.dispose();
  return {colour, shadow, offsets, shadowOffsets, frames, error};
}

const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright-core');
const browser = await chromium.launch({
  executablePath:process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,
  args:(process.env.PLAYWRIGHT_CHROMIUM_ARGS ?? '').split(' ').filter(Boolean),
});
try {
  const page = await browser.newPage();
  const entry = new URL('tree-motion-check.html', process.argv[2]);
  await page.route(entry.href, route => route.fulfill({contentType:'text/html',body:'<!doctype html>'}));
  await page.goto(entry.href);
  const {colour, shadow, offsets, shadowOffsets, frames, error} = await page.evaluate(measure);
  assert.equal(error,0);
  assert.deepEqual(shadow,colour);
  for (const [i,[near,far]] of colour.entries()) {
    assert.equal(near.reduce((a,b) => a+b),16-i);
    assert.ok(near.every((value,pixel) => value + far[pixel] === 1));
  }
  assert.deepEqual(shadowOffsets,offsets);
  const [calm,light,strong,later,replay] = frames;
  assert.deepEqual(calm,[0,0]);
  assert.ok(light[0]>0 && strong[0]>light[0]);
  assert.notEqual(strong[0],later[0]);
  assert.deepEqual(strong,replay);
  assert.ok(frames.every(([,far])=>far===0));
  const [root,half,tip,mid,end,far,leaf] = offsets;
  assert.deepEqual([root,end,far],[0,0,0]);
  assert.ok(tip > .01 && Math.abs(leaf-tip) > .002);
  assert.ok(Math.abs(half-tip/4) < .003 && Math.abs(mid-tip/2) < .003);
  console.log('All 17 tree fade levels and wind offsets agree in colour and depth', offsets);
} finally {
  await browser.close();
}
