import {projectSun} from './generated/scene-projections.mjs';
import {threeMaterials} from './surface-appearance.mjs';

// Focal-plane coordinates relative to the viewport centre, and tangent units per
// central pixel. A zero scale means the source is outside the aperture.
export function solarProjection(camera,sun,yUp,height,out,principal) {
  if(!sun)return out.set(0,0,0);
  if(yUp)out.set(sun.x,sun.z,-sun.y);else out.copy(sun);
  out.transformDirection(camera.matrixWorldInverse);
  const m=camera.projectionMatrix.elements;
  return projectSun(out,principal,out.x,out.y,out.z,sun.z,height,m[0],m[5],m[8],m[9]);
}

export function solarLens(T,scene,signal) {
  // Sample the covered disc on the GPU after geometry, cloud and glass.
  // The colour already includes occlusion from the current camera.
  const sample=new T.FramebufferTexture(4,4);
  sample.magFilter=sample.minFilter=T.LinearFilter;
  const extent=new T.Vector2(), source=new T.Vector3(), corner=new T.Vector2();
  const inactive=new T.Vector3(), principal=new T.Vector2();
  const uniforms={principal:{value:principal},solarSample:{value:sample},source:{value:source},extent:{value:extent},solarSine:{value:0}};
  const plane=new T.Mesh(new T.PlaneGeometry(2,2), new T.ShaderMaterial({
    uniforms,transparent:true,depthWrite:false,depthTest:false,blending:T.AdditiveBlending,
    vertexShader:threeMaterials.SolarVertexStage, fragmentShader:threeMaterials.SolarFragmentStage,
  }));
  plane.name='Camera glare';
  plane.frustumCulled=false;
  plane.renderOrder=100;
  plane.onBeforeRender=renderer=>{
    uniforms.source.value=renderer.getRenderTarget()?inactive:source;
    if(!renderer.getRenderTarget())renderer.copyFramebufferToTexture(corner,sample);
    plane.material.uniformsNeedUpdate=true;
  };
  scene.add(plane);
  signal.addEventListener('abort',()=>{
    plane.removeFromParent();
    sample.dispose();
    plane.geometry.dispose();
    plane.material.dispose();
  },{once:true});
  return (renderer,camera,sun)=>{
    renderer.getDrawingBufferSize(extent);
    solarProjection(camera,sun,true,extent.y,source,principal);
    plane.visible=source.z>0 && extent.x>=4 && extent.y>=4;
    if(!plane.visible)return;
    uniforms.solarSine.value=sun.z;
    corner.set(Math.round(extent.x*.5+source.x/source.z)-2,Math.round(extent.y*.5+source.y/source.z)-2);
    corner.x=T.MathUtils.clamp(corner.x,0,extent.x-4);
    corner.y=T.MathUtils.clamp(corner.y,0,extent.y-4);
  };
}
