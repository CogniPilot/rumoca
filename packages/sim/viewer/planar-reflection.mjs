// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import * as T from './vendor/three.module.mjs';

// A horizontal floor through the origin in the renderer's coordinate system.
export function planarReflection(renderer,scene,vertical,layer=0){
  const mirror=new T.PerspectiveCamera(),aim=new T.Vector3();
  mirror.layers.set(layer);
  const buffer=new T.WebGLRenderTarget(2,2,{
    minFilter:T.LinearMipmapLinearFilter,generateMipmaps:true
  });
  const matrix=new T.Matrix4(),blur={value:2};
  const uniforms={reflection:{value:buffer.texture},mirrorProjection:{value:matrix},blur};
  function update(camera,floor,fleet){
    const w=Math.max(1,Math.min(fleet?860:1100,Math.ceil(renderer.domElement.width*(fleet ? .48 : .68))));
    const h=Math.max(1,Math.round(w/camera.aspect));
    buffer.setSize(w,h);
    blur.value=Math.max(1.3,Math.log2(h/115));
    mirror.projectionMatrix.copy(camera.projectionMatrix);
    mirror.projectionMatrixInverse.copy(camera.projectionMatrixInverse);
    mirror.position.copy(camera.position);
    mirror.position[vertical]*=-1;
    camera.getWorldDirection(aim);
    aim[vertical]*=-1;
    mirror.up.set(0,0,0);
    mirror.up[vertical]=-1;
    mirror.lookAt(aim.add(mirror.position));
    mirror.updateMatrixWorld();
    matrix.multiplyMatrices(mirror.projectionMatrix,mirror.matrixWorldInverse);
    const target=renderer.getRenderTarget();
    const visible=floor.visible;
    floor.visible=false;
    try{
      renderer.setRenderTarget(buffer);
      renderer.render(scene,mirror);
    }finally{
      renderer.setRenderTarget(target);
      floor.visible=visible;
    }
  }
  return {uniforms,update};
}
