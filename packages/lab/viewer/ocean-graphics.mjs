import {graphicsProfiles as oceanProfiles} from './gui-actions.mjs';
import {waterBuffer,waterEffects,waterResolution,waterShadowFit,waterShadowFocus} from './generated/earth-materials.mjs';
export {oceanProfiles};

export function oceanQuality(mobile,...choices){
  for(const choice of choices){
    if(choice==='fast')return 'low';
    if(choice==='medium')return 'balanced';
    if(Object.hasOwn(oceanProfiles,choice))return choice;
  }
  return mobile?'low':'balanced';
}

export function oceanPixelRatio(profile,mobile,width,height,dpr,scale=1){
  return waterBuffer(profile.pixels,profile.ratio,profile.detail,Number(mobile),width,height,dpr,scale).pixelRatio;
}

export class OceanResolution {
  constructor(interval){
    this.interval=interval;
    this.reset();
  }
  reset(){
    this.scale=1;
    this.pause();
  }
  pause(){
    this.start=undefined;
    this.window=undefined;
  }
  sample({endMs,gapMs,previousDrawMs=0}){
    if(this.start===undefined){
      this.start=endMs;
      this.window={frames:0,late:0,work:0,steady:this.window?.steady??0};
      return false;
    }
    const w=this.window;
    this.window=waterResolution(this.interval,endMs-this.start,gapMs,previousDrawMs,
      w.frames,w.late,w.work,w.steady,this.scale);
    if(this.window.ready)this.start=undefined;
    this.scale=this.window.scale;
    return Boolean(this.window.changed);
  }
}

export function oceanProfile(quality,mobile,disabled=[]){
  const p=oceanProfiles[quality], enabled=key=>Number(!disabled.includes(key));
  const effects=waterEffects(p.detail,p.shadow,p.shafts,Number(mobile),enabled('reflections'),
    enabled('refraction'),enabled('shadows'),enabled('spray'),enabled('breakers'),enabled('shafts'));
  return {...p,shadow:effects.shadow,skipCaptures:!effects.reflections,refraction:!!effects.refraction,
    spray:!!effects.spray,breakers:!!effects.breakers,shafts:effects.shafts};
}

export function markShadowMesh(node){
  if(!node.isMesh||node.material?.transparent||node.material?.isShaderMaterial)return;
  node.receiveShadow=true;
  node.castShadow=node.name!=='Harbor bathymetry';
}

// Reuse one orthographic sun map across reflection, refraction and main view.
export function harborShadows(T,renderer,sun){
  const shadow=sun.shadow;
  renderer.shadowMap.type=T.PCFSoftShadowMap;
  renderer.shadowMap.autoUpdate=false;
  const focus=new T.Vector3();
  function configure(resolution){
    resolution=Math.min(resolution,renderer.capabilities?.maxTextureSize??resolution);
    if(resolution!==shadow.mapSize.x||!resolution){
      shadow.map?.dispose();shadow.map=null;
    }
    renderer.shadowMap.enabled=sun.castShadow=Boolean(resolution);
    if(!resolution){
      sun.position.sub(sun.target.position);
      sun.target.position.set(0,0,0);sun.target.updateMatrixWorld();
      return;
    }
    shadow.mapSize.set(resolution,resolution);
    resize(27);
  }
  let fit;
  function resize(radius){
    fit=waterShadowFit(radius,shadow.mapSize.x);
    Object.assign(shadow.camera,{left:-radius,right:radius,bottom:-radius,top:radius,
      near:fit.nearPlane,far:fit.farPlane});
    shadow.camera.updateProjectionMatrix();
    shadow.bias=fit.bias;
    shadow.normalBias=fit.normalBias;
  }
  function update(direction,eye,center,cruiser=false,walk=null,overview=null){
    if(!sun.castShadow)return;
    const anchor=overview??walk?.center;
    const view=waterShadowFocus(center.distanceTo(eye),Number(Boolean(cruiser)),Number(Boolean(overview)),
      Number(Boolean(walk)),walk?.radius??0,anchor?eye.distanceTo(anchor):0);
    focus.copy(center).lerp(eye,view.follow);
    focus.z=center.z*(1-view.follow);
    if(anchor)focus.lerp(anchor,view.anchor);
    if(view.radius!==shadow.camera.right)resize(view.radius);
    sun.target.position.copy(focus);
    sun.target.updateMatrixWorld();
    sun.position.copy(focus).addScaledVector(direction,fit.lightDistance);
    renderer.shadowMap.needsUpdate=true;
  }
  return {configure,update,dispose:()=>shadow.dispose()};
}
