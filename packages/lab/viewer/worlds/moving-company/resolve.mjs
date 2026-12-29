// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';

// Resolve the studio in linear light before the final display transfer.
// The mirror already has a filtered mip chain and never needs MSAA.
export function presentationPass(renderer) {
  const target=new T.WebGLRenderTarget(1,1,{
    samples:Math.min(4,renderer.capabilities.maxSamples),
    type:renderer.extensions.has('EXT_color_buffer_float')?T.HalfFloatType:T.UnsignedByteType,
  });
  const scene=new T.Scene();
  const quad=new T.Mesh(new T.PlaneGeometry(2,2),
    new T.MeshBasicMaterial({map:target.texture,depthWrite:false,depthTest:false}));
  const lens=new T.OrthographicCamera(-1,1,1,-1,0,2);
  lens.position.z=1;
  scene.add(quad);
  const size=new T.Vector2();
  return (world,camera)=>{
    renderer.getDrawingBufferSize(size);
    target.setSize(size.x,size.y);
    renderer.setRenderTarget(target);
    renderer.render(world,camera);
    renderer.setRenderTarget(null);
    renderer.render(scene,lens);
  };
}
