// Keep the original IDs for bookmarks, saved sessions and the performance HUD.
export const oceanProfiles={
  low:{target:20,pixels:1050000,ratio:1,capture:.625,mesh:96,sky:1,foam:320,detail:1,shadow:0,shafts:0,
    vertexSlope:true,compactReflection:true,skipCaptures:true,description:'Sky reflections, shoreline foam and hull wakes.'},
  balanced:{target:10,pixels:2073600,ratio:1,capture:1,mesh:136,sky:2,foam:512,detail:2,shadow:2048,shafts:6,
    compactReflection:true,compactOnMobile:true,description:'Compact scene reflections and moderate wave detail.'},
  high:{target:5,pixels:3686400,ratio:1.5,capture:1.75,mesh:192,sky:3,foam:768,detail:3,shadow:4096,shafts:14,
    description:'Full water detail and higher resolution.'}
};

export function oceanQuality(mobile,...choices){
  for(const choice of choices){
    if(choice==='fast')return 'low';
    if(choice==='medium')return 'balanced';
    if(Object.hasOwn(oceanProfiles,choice))return choice;
  }
  return mobile?'low':'balanced';
}

// The limits apply to the 3D drawing buffer. DOM instruments stay at native resolution.
export function oceanPixelRatio(profile,mobile,width,height,dpr,scale=1){
  const pixels=mobile?Math.min(profile.pixels,profile.detail<2?420000:900000):profile.pixels;
  const cap=mobile?Math.min(profile.ratio,1):profile.ratio;
  // Supersample fine rigging, rails and spray on 1x desktop displays.
  const sampling=!mobile&&profile.detail===3?Math.max(dpr,4/3):dpr;
  return Math.min(sampling,cap,Math.sqrt(pixels/Math.max(1,width*height)))*scale;
}

// Missed deadlines include GPU back-pressure, which CPU draw times alone miss.
// Ignore isolated late callbacks. Recover slowly to avoid repeated reallocations.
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
    this.steady=0;
  }
  sample({endMs,gapMs,previousDrawMs=0}){
    if(this.start===undefined){
      this.start=endMs;
      this.late=this.frames=this.work=0;
      return false;
    }
    this.frames++;
    this.work+=previousDrawMs;
    if(gapMs>1.4*this.interval||previousDrawMs>this.interval)this.late++;
    const elapsed=endMs-this.start;
    if(elapsed<600)return false;
    const rate=this.frames*this.interval/elapsed;
    const overloaded=this.late>=3&&(rate<.94||this.work>this.frames*this.interval*.9);
    const steady=rate>=.97&&this.late<=1&&this.work<this.frames*this.interval*.63;
    this.steady=steady?this.steady+elapsed:0;
    this.start=undefined;
    const prior=this.scale;
    if(overloaded)this.scale=Math.max(.6,prior-.2);
    else if(this.steady>=6000)this.scale=Math.min(1,prior+.1);
    if(Math.abs(this.scale-prior)<.001)return false;
    this.steady=0;
    return true;
  }
}

// Each preset is a ceiling. Restore the user's exclusions when switching back.
export function oceanProfile(quality,mobile,disabled=[]){
  const p=oceanProfiles[quality];
  const reflections=!p.skipCaptures&&!disabled.includes('reflections');
  const refraction=reflections&&p.detail===3&&!disabled.includes('refraction');
  const shadow=disabled.includes('shadows')?0:Math.min(p.shadow,mobile?1024:Infinity);
  return {...p,shadow,skipCaptures:!reflections,refraction,
    spray:p.detail>=2&&!disabled.includes('spray'),
    breakers:!disabled.includes('breakers'),
    shafts:disabled.includes('shafts')?0:p.shafts};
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
    fit(27);
  }
  function fit(radius){
    Object.assign(shadow.camera,{left:-radius,right:radius,bottom:-radius,top:radius,near:.2,far:Math.max(115,radius*2.4)});
    shadow.camera.updateProjectionMatrix();
    // Keep the filter footprint clear of the curved gelcoat at grazing angles.
    shadow.bias=-.00012*radius/27;
    shadow.normalBias=Math.min(.045,3.4*radius/shadow.mapSize.x);
  }
  function update(direction,eye,center,cruiser=false,walk=null,overview=null){
    if(!sun.castShadow)return;
    // A moving boat must stay on the same shadow texels through translation,
    // heave and camera orbit. Transfer focus smoothly to a distant free camera.
    const distance=center.distanceTo(eye);
    // Close enough to see the cruiser rails, keep several texels across each tube.
    let radius=cruiser?8+19*T.MathUtils.smoothstep(distance,8,22):27;
    const follow=T.MathUtils.smoothstep(distance,14,30);
    focus.copy(center).lerp(eye,follow);
    focus.z=center.z*(1-follow);
    // Walking motion must not drag the sampling grid across stationary ropes.
    // Keep the whole loop and spur in one fixed projection, including on turns.
    if(overview){
      focus.copy(overview);
      radius=T.MathUtils.clamp(eye.distanceTo(overview)*.66,18,64);
    }else if(walk){
      const close=Math.min(27,Math.ceil(walk.radius)+2);
      const away=T.MathUtils.smoothstep(eye.distanceTo(walk.center),close,close+10);
      focus.lerp(walk.center,1-away);
      radius=T.MathUtils.lerp(close,radius,away);
    }
    if(radius!==shadow.camera.right)fit(radius);
    sun.target.position.copy(focus);
    sun.target.updateMatrixWorld();
    sun.position.copy(focus).addScaledVector(direction,Math.max(55,1.2*radius));
    renderer.shadowMap.needsUpdate=true;
  }
  return {configure,update,dispose:()=>shadow.dispose()};
}
