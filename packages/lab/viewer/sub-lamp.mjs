// Modified by Rumoca for depth-limited underwater sunlight scattering.
// Integrate single scattering only along the part of each viewing ray lit by submerged fixtures.
// The main pass supplies the visible surface distance. A small lamp-depth map
// stops a bulkhead from lighting the water in the compartment behind it.

import {SubmergedLampVertexStage,submergedLampFragment,lampLayout} from './generated/earth-materials.mjs';
import {lampCapture,lampProjector} from './generated/scene-projections.mjs';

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
  const {slots:maxLamps,tileSize}=lampLayout,plan={},projector={};
  const shadow=new T.WebGLRenderTarget(maxLamps*tileSize,tileSize);
  shadow.scissorTest=true;
  shadow.depthTexture=new T.DepthTexture(shadow.width,shadow.height,T.UnsignedIntType);
  const lightCamera=new T.PerspectiveCamera(60,1,.045,20);
  const pass=new T.Scene(),screen=new T.OrthographicCamera(-1,1,1,-1,0,1);
  const target=new T.Vector3(),size=new T.Vector2();
  const cachedLamps=[],oldPoses=Array.from({length:maxLamps},()=>new T.Matrix4());
  const u={...caustics.uniforms,...ocean.lightField.uniforms,seaLevel:ocean.U.tide,
    eyeToWorld:{value:new T.Matrix4()},shaftSteps:{value:0},image:{value:color.texture},depth:{value:color.depthTexture},shadowDepth:{value:shadow.depthTexture},
    glowCount:{value:0},eyeToHull:{value:oldPoses.map(()=>new T.Matrix4())},
    inverseProjection:{value:new T.Matrix4()},eyeToLamp:{value:oldPoses.map(()=>new T.Matrix4())},lampProjection:{value:oldPoses.map(()=>new T.Vector4())},
    beam:{value:oldPoses.map(()=>new T.Vector4())},lampColor:{value:oldPoses.map(()=>new T.Color())},lampCount:{value:0},strength:{value:new Float32Array(maxLamps)},frame:{value:-1},steps:{value:0}};
  const material=new T.ShaderMaterial({uniforms:u,depthTest:false,depthWrite:false,
    vertexShader:SubmergedLampVertexStage,
    fragmentShader:submergedLampFragment(ocean.lightField.glsl)});
  pass.add(new T.Mesh(new T.PlaneGeometry(2,2),material));
  const draw=(scene,eye,profile,lights,frame=-1,thumbnail=false,glowingHulls=[],pictureSize)=>{
    const destination=renderer.getRenderTarget();
    const extent=destination??pictureSize;
    if(extent)size.set(extent.width,extent.height);
    else renderer.getDrawingBufferSize(size);
    lampCapture(plan,lights.length,glowingHulls.length,profile.shafts,u.sunStrength.value,
      profile.detail,Number(thumbnail),Number(!!destination),frame,size.x,size.y,highSamples);
    // Three applies mesh fog after tone mapping when drawing to the canvas.
    // Match the water shader and onboard optics by blending in scene-linear
    // space first. A waterline target already supplies that linear buffer.
    if(plan.bypass){renderer.render(scene,eye);return;}
    u.frame.value=frame;
    u.shaftSteps.value=plan.sunSteps;
    u.lampCount.value=plan.lamps;
    u.glowCount.value=plan.glows;
    u.steps.value=plan.steps;
    eye.updateWorldMatrix(true,false);
    u.eyeToWorld.value.copy(eye.matrixWorld);
    for(let i=0;i<plan.glows;i++){
      const hull=glowingHulls[i];
      hull.updateWorldMatrix(true,false);
      u.eyeToHull.value[i].copy(hull.matrixWorld).invert().multiply(eye.matrixWorld);
    }
    for(let slot=0;slot<u.lampCount.value;slot++){
      const light=lights[slot],cone=u.beam.value[slot];
      lampProjector(projector,light.angle,light.penumbra,light.intensity,light.userData.scatterGain??1);
      const projectionChanged=cone.x!==projector.slope||cone.y!==light.distance;
      cone.set(projector.slope,light.distance,projector.outerCosine,projector.innerCosine);
      lightCamera.fov=projector.fieldDegrees;lightCamera.far=light.distance;lightCamera.updateProjectionMatrix();
      const projection=lightCamera.projectionMatrix.elements;
      u.lampProjection.value[slot].set(projection[0],projection[5],projection[10],projection[14]);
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
      u.strength.value[slot]=projector.power;
      u.eyeToLamp.value[slot].multiplyMatrices(lightCamera.matrixWorldInverse,eye.matrixWorld);
    }
    cachedLamps.length=u.lampCount.value;
    const source=thumbnail?preview:color;
    if(source.samples!==plan.samples){source.dispose();source.samples=plan.samples;}
    source.setSize(size.x,size.y);
    u.image.value=source.texture;u.depth.value=source.depthTexture;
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
