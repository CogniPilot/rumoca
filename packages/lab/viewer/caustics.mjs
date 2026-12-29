import {bindSkinLight,harborSunRay} from './generated/earth-materials.mjs';

// The periodic flux texture is ray-traced offline. Reuse a shadow depth map
// for each sun angle for the underwater terrain.
export function wreckCaustics(T,renderer,water){
  const flux=new T.TextureLoader().load(new URL('./assets/caustic-flux.png',import.meta.url).href);
  flux.wrapS=flux.wrapT=T.RepeatWrapping;
  const shadow=new T.WebGLRenderTarget(512,512);
  shadow.depthTexture=new T.DepthTexture(512,512,T.UnsignedIntType);
  const shadowScene=new T.Scene();
  shadowScene.overrideMaterial=new T.MeshBasicMaterial({side:T.DoubleSide});
  const light=new T.OrthographicCamera(-29,29,15,-15,.05,85);
  const center=new T.Vector3(16,0,-10),lastRay=new T.Vector3();
  const u={wreckFlux:{value:flux},wreckDepth:{value:shadow.depthTexture},
    wreckProjection:{value:new T.Matrix4()},waterRay:{value:new T.Vector3()},sunStrength:{value:0},causticShift:{value:new T.Vector2()}};
  function lightSkin(material,tide){
    material.onBeforeCompile=shader=>bindSkinLight(shader,{
      wreckFlux:u.wreckFlux,waterRay:u.waterRay,sunStrength:u.sunStrength,causticShift:u.causticShift,seaLevel:tide
    });
    material.customProgramCacheKey=()=>'submerged-skin-flux';
  }
  return {uniforms:u,lightSkin,occluders:shadowScene,update(t,enabled=true){
    const sun=water.U.sunDir.value;
    const state=harborSunRay(t,enabled?1:0,sun.x,sun.y,sun.z,water.U.storm.value,lastRay.x,lastRay.y,lastRay.z);
    u.sunStrength.value=state.strength;
    if(!state.lit)return;
    u.causticShift.value.set(state.shiftX,state.shiftY);
    const ray=u.waterRay.value.set(state.rayX,state.rayY,state.rayZ);
    if(state.refresh){
      const old=renderer.getRenderTarget();
      light.position.set(state.lightX,state.lightY,state.lightZ);
      light.up.set(1,0,0);light.lookAt(center);light.updateMatrixWorld();
      u.wreckProjection.value.multiplyMatrices(light.projectionMatrix,light.matrixWorldInverse);
      try{
        renderer.setRenderTarget(shadow);renderer.render(shadowScene,light);lastRay.copy(ray);
      }finally{renderer.setRenderTarget(old);}
    }
  }};
}
