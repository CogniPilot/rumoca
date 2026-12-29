import {test} from 'node:test';
import assert from 'node:assert/strict';
import {bindOpaqueDepth} from '../viewer/opaque-depth.mjs';

function harness() {
  let target=null;
  const calls=[];
  const gl={
    drawingBufferWidth:804, drawingBufferHeight:453, READ_FRAMEBUFFER:1, DEPTH_BUFFER_BIT:2, NEAREST:3,
    bindFramebuffer(read, source) {assert.equal(read,this.READ_FRAMEBUFFER);assert.equal(source,null);},
    blitFramebuffer(...args) {calls.push({target,args});}
  };
  const renderer={
    capabilities:{isWebGL2:true}, info:{render:{frame:1}},
    getRenderTarget(){return target;},setRenderTarget(value){target=value;},getContext(){return gl;}
  };
  return {renderer,calls,gl};
}

function volume(scene) {
  const uniforms={solidDepth:{},clipToSolid:{}};
  const mesh={material:{uniforms}};
  const dispose=bindOpaqueDepth(scene,mesh);
  return {dispose,uniforms,render:renderer=>mesh.onBeforeRender(renderer)};
}

test('wing and cone volumes stop at the same canvas depth with one resolve per frame',()=>{
  const scene={}, a=volume(scene), b=volume(scene);
  const {renderer,calls,gl}=harness();
  assert.equal(calls.length,0);
  a.render(renderer);
  b.render(renderer);
  assert.equal(calls.length,1);
  assert.equal(renderer.getRenderTarget(),null);
  assert.deepEqual(calls[0].args,[0,0,804,453,0,0,804,453,gl.DEPTH_BUFFER_BIT,gl.NEAREST]);
  assert.equal(a.uniforms.clipToSolid.value,true);
  assert.equal(a.uniforms.solidDepth.value,b.uniforms.solidDepth.value);
  assert.equal(a.uniforms.solidDepth.value,calls[0].target.depthTexture);
  a.dispose();
  gl.drawingBufferWidth=640;
  renderer.info.render.frame++;
  b.render(renderer);
  assert.equal(calls.length,2);
  assert.equal(calls[1].target.width,640);
  let disposed=0;
  calls[1].target.addEventListener('dispose',()=>disposed++);
  b.dispose();
  assert.equal(disposed,1);
});

test('auxiliary optics never reuse depth from the main camera and failures restore the canvas',()=>{
  const {renderer,calls,gl}=harness();
  const a=volume({});
  a.render(renderer);
  const optics={};
  renderer.setRenderTarget(optics);
  a.render(renderer);
  assert.equal(renderer.getRenderTarget(),optics);
  assert.equal(calls.length,1);
  assert.equal(a.uniforms.solidDepth.value,null);
  assert.equal(a.uniforms.clipToSolid.value,false);
  renderer.setRenderTarget(null);
  renderer.info.render.frame++;
  gl.blitFramebuffer=()=>{throw Error('lost drawing buffer')};
  assert.throws(()=>a.render(renderer),/lost drawing buffer/);
  assert.equal(renderer.getRenderTarget(),null);
  a.dispose();
});
