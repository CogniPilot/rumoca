// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';
import {MovingDepthVertex as vertexShader, MovingDepthFragment as fragmentShader} from '../../generated/moving-materials.mjs';

export function floorShadows(scene,renderer,sun,batch){
  const size=batch?1024:2048;
  const texture=new T.WebGLRenderTarget(size,size,{
    minFilter:T.LinearMipmapLinearFilter,generateMipmaps:true,
  });
  const camera=new T.OrthographicCamera(-1,1,1,-1,.01,16);
  camera.layers.set(1);
  camera.up.set(0,0,1);
  const region={value:new T.Vector3()};
  const slope={value:new T.Vector2()};
  const depth=new T.ShaderMaterial({vertexShader,fragmentShader,uniforms:{slope},side:T.DoubleSide});
  const clear=new T.Color();
  const light=new T.Vector3();
  let dirty=true;
  function update(){
    const radius=sun.shadow.camera.right;
    if(batch && radius>48) {
      region.value.z=0;
      return false;
    }
    if(!batch && !dirty)return true;
    dirty=false;
    const {x,z}=sun.target.position;
    light.subVectors(sun.position,sun.target.position);
    slope.value.set(light.x/light.y,light.z/light.y);
    region.value.set(x,z,.5/radius);
    Object.assign(camera,{left:-radius,right:radius,top:radius,bottom:-radius});
    camera.position.set(x,-4,z);
    camera.lookAt(x,0,z);
    camera.updateProjectionMatrix();
    const background=scene.background;
    const material=scene.overrideMaterial;
    const alpha=renderer.getClearAlpha();
    renderer.getClearColor(clear);
    scene.background=null;
    scene.overrideMaterial=depth;
    renderer.setClearColor(0,0);
    renderer.setRenderTarget(texture);
    renderer.render(scene,camera);
    renderer.setRenderTarget(null);
    renderer.setClearColor(clear,alpha);
    scene.overrideMaterial=material;
    scene.background=background;
    return true;
  }
  return {uniforms:{region,elevationMask:{value:texture.texture}},update,invalidate(){dirty=true;}};
}
