// Modified by Rumoca for depth-limited underwater sunlight scattering.
// Integrate single scattering only along the part of each viewing ray lit by submerged fixtures.
// The main pass supplies the visible surface distance. A small lamp-depth map
// stops a bulkhead from lighting the water in the compartment behind it.

import {SubmergedLampVertexStage,submergedLampFragment} from './generated/earth-materials.mjs';

export function underwaterLamp(T,renderer,caustics,ocean){
  const {occluders}=caustics;
  const color=new T.WebGLRenderTarget(1,1,{type:T.HalfFloatType});
  color.depthTexture=new T.DepthTexture(1,1,T.UnsignedIntType);
  const preview=color.clone();preview.depthTexture=new T.DepthTexture(1,1,T.UnsignedIntType);
  // The fullscreen scattering pass samples this color buffer. Canvas MSAA alone
  // cannot recover silhouette coverage already lost here.
  const gl=renderer.getContext();
  if(renderer.capabilities.isWebGL2&&gl.getContextAttributes()?.antialias){
    const colorCounts=gl.getInternalformatParameter(gl.RENDERBUFFER,gl.RGBA16F,gl.SAMPLES);
    const depthCounts=gl.getInternalformatParameter(gl.RENDERBUFFER,gl.DEPTH_COMPONENT24,gl.SAMPLES);
    color.samples=Math.max(0,...Array.from(colorCounts).filter(n=>n<=4&&depthCounts.includes(n)));
  }
  const highSamples=color.samples;
  const maxLamps=5,tileSize=128;
  const shadow=new T.WebGLRenderTarget(maxLamps*tileSize,tileSize);
  shadow.scissorTest=true;
  shadow.depthTexture=new T.DepthTexture(shadow.width,shadow.height,T.UnsignedIntType);
  const lightCamera=new T.PerspectiveCamera(60,1,.045,20);
  const pass=new T.Scene(),screen=new T.OrthographicCamera(-1,1,1,-1,0,1);
  const target=new T.Vector3(),size=new T.Vector2();
  const cachedLamps=[],oldPoses=Array.from({length:maxLamps},()=>new T.Matrix4());
  const u={...caustics.uniforms,...ocean.lightField.uniforms,seaLevel:ocean.U.tide,
    eyeToWorld:{value:new T.Matrix4()},shaftSteps:{value:0},image:{value:color.texture},depth:{value:color.depthTexture},shadowDepth:{value:shadow.depthTexture},
    glowCount:{value:0},eyeToHull:{value:Array.from({length:5},()=>new T.Matrix4())},
    inverseProjection:{value:new T.Matrix4()},eyeToLamp:{value:oldPoses.map(()=>new T.Matrix4())},lampProjection:{value:oldPoses.map(()=>new T.Matrix4())},
    beam:{value:oldPoses.map(()=>new T.Vector4())},lampColor:{value:oldPoses.map(()=>new T.Color())},lampCount:{value:0},strength:{value:new Float32Array(maxLamps)},frame:{value:-1},steps:{value:12}};
  const material=new T.ShaderMaterial({uniforms:u,depthTest:false,depthWrite:false,
    vertexShader:SubmergedLampVertexStage,
    fragmentShader:submergedLampFragment(ocean.lightField.glsl)});
  pass.add(new T.Mesh(new T.PlaneGeometry(2,2),material));
  const draw=(scene,eye,profile,lights,frame=-1,thumbnail=false,glowingHulls=[],pictureSize)=>{
    u.frame.value=frame;
    u.shaftSteps.value=thumbnail||u.sunStrength.value<=.001?0:profile.shafts;
    u.lampCount.value=Math.min(maxLamps,lights.length);
    u.glowCount.value=glowingHulls.length;
    for(const [i,hull] of glowingHulls.entries())u.eyeToHull.value[i].copy(hull.matrixWorld).invert().multiply(eye.matrixWorld);
    const destination=renderer.getRenderTarget();
    // Three applies mesh fog after tone mapping when drawing to the canvas.
    // Match the water shader and onboard optics by blending in scene-linear
    // space first. A waterline target already supplies that linear buffer.
    if(!u.shaftSteps.value && destination && frame<0 && !lights.length && !glowingHulls.length){renderer.render(scene,eye);return;}
    eye.updateMatrixWorld();
    u.eyeToWorld.value.copy(eye.matrixWorld);
    for(let slot=0;slot<u.lampCount.value;slot++){
      const light=lights[slot],cone=u.beam.value[slot];
      const range=light.distance,angle=light.angle,slope=Math.tan(angle);
      const projectionChanged=cone.x!==slope||cone.y!==range;
      cone.set(slope,range,Math.cos(angle),Math.cos(angle*(1-light.penumbra)));
      lightCamera.fov=2*angle*180/Math.PI;lightCamera.far=range;lightCamera.updateProjectionMatrix();
      u.lampProjection.value[slot].copy(lightCamera.projectionMatrix);
      u.lampColor.value[slot].copy(light.color);
      light.getWorldPosition(lightCamera.position);light.target.getWorldPosition(target);
      lightCamera.lookAt(target);lightCamera.updateMatrixWorld();
      if(projectionChanged || light!==cachedLamps[slot] || !lightCamera.matrixWorld.equals(oldPoses[slot])){
        shadow.viewport.set(slot*tileSize,0,tileSize,tileSize);
        shadow.scissor.copy(shadow.viewport);
        renderer.setRenderTarget(shadow);renderer.render(occluders,lightCamera);
        renderer.setRenderTarget(destination);
        cachedLamps[slot]=light;oldPoses[slot].copy(lightCamera.matrixWorld);
      }
      u.strength.value[slot]=.0045*light.intensity*(light.userData.scatterGain??1);
      u.eyeToLamp.value[slot].multiplyMatrices(lightCamera.matrixWorldInverse,eye.matrixWorld);
    }
    cachedLamps.length=u.lampCount.value;
    if(pictureSize)size.set(pictureSize.width,pictureSize.height);
    else renderer.getDrawingBufferSize(size);
    const source=thumbnail?preview:color;
    // Never allocate a second multisampled image inside the split view.
    const samples=!destination&&profile.detail===3&&size.x*size.y<=2304000?highSamples:0;
    if(source.samples!==samples){source.dispose();source.samples=samples;}
    source.setSize(destination?.width??size.x,destination?.height??size.y);
    u.image.value=source.texture;u.depth.value=source.depthTexture;
    u.steps.value=profile.detail===1?6:profile.detail===2?10:16;
    u.inverseProjection.value.copy(eye.projectionMatrixInverse);
    renderer.setRenderTarget(source);renderer.render(scene,eye);
    renderer.setRenderTarget(destination);renderer.render(pass,screen);
  };
  draw.preload=async()=>{
    await renderer.compileAsync(occluders,lightCamera);
    await renderer.compileAsync(pass,screen);
  };
  draw.dispose=()=>{color.dispose();preview.dispose();shadow.dispose();pass.children[0].geometry.dispose();material.dispose();};
  return draw;
}
