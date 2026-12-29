// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import * as T from './vendor/three.module.mjs';
import {GLTFLoader} from './vendor/gltf-loader.mjs';

import {buildAsset,fleet,cartonStock} from './fleet.mjs';
import {decode,playback} from './playback.mjs';
import {studioMap} from './worlds/moving-company/surfaces.mjs';
import {planarReflection} from './planar-reflection.mjs';
import {guardedFrame,showPageError} from './frame-errors.mjs';

const get=id=>document.getElementById(id);

function lights(scene,renderer) {
  scene.background=new T.Color(0xb7cad7);
  scene.fog=new T.FogExp2(0xbbcfde,.008);
  scene.add(new T.HemisphereLight(0xeaf5ff,0x9099aa,1.95));
  const sun=new T.DirectionalLight(0xfff4df,2.3);
  sun.castShadow=true;
  sun.shadow.mapSize.set(2048,2048);
  sun.shadow.normalBias=.01;
  sun.shadow.bias=-.00005;
  scene.add(sun);
  const mirror=planarReflection(renderer,scene,'z');
  const material=new T.MeshStandardMaterial({color:0x95aebe,roughness:.68});
  material.onBeforeCompile=shader=>{
    Object.assign(shader.uniforms,mirror.uniforms);
    shader.vertexShader='varying vec2 gridUV;\n'+shader.vertexShader.replace('#include <begin_vertex>',
      '#include <begin_vertex>\n gridUV=position.xy;');
    shader.fragmentShader='varying vec2 gridUV; uniform sampler2D reflection; uniform mat4 mirrorProjection; uniform float blur;\n'+shader.fragmentShader.replace('#include <color_fragment>',`
      #include <color_fragment>
      vec2 dx=max(fwidth(gridUV),vec2(.0001));
      vec2 width=abs(fract(gridUV-.5)-.5)/dx;
      float lines=1.-smoothstep(.0,1.0,min(width.x,width.y));
      diffuseColor.rgb=mix(diffuseColor.rgb,vec3(1.),lines*.33*(1.-smoothstep(.025,.23,max(dx.x,dx.y))));
    `).replace('#include <opaque_fragment>',`
      vec4 q=mirrorProjection*vec4(gridUV,0.,1.);
      vec2 uv=.5*(q.xy/q.w+1.);
      vec3 image=textureLod(reflection,uv,blur).rgb;
      float gloss=.22-.12*smoothstep(15.,90.,length(vViewPosition));
      outgoingLight=mix(outgoingLight,image,gloss);
      #include <opaque_fragment>
    `);
  };
  const floor=new T.Mesh(new T.PlaneGeometry(1800,1800),material);
  floor.receiveShadow=true;
  scene.add(floor);
  renderer.shadowMap.autoUpdate=false;
  let many;
  return {
    fit(cols){
      many=cols>1;
      const d=Math.max(4,2.27*cols+1);
      sun.position.set(6,-4,10).setLength(2*d);
      const camera=sun.shadow.camera;
      Object.assign(camera,{left:-d,right:d,bottom:-d,top:d,near:.1,far:4*d});
      camera.updateProjectionMatrix();
    },
    render(camera){
      renderer.shadowMap.needsUpdate=true;
      mirror.update(camera,floor,many);
      renderer.render(scene,camera);
    }
  };
}

function orbit(canvas,camera){
  let angle=-1.37,pitch=.67,distance=18;
  const aim=new T.Vector3(0,0,.65),orientation=new T.Quaternion();
  function update(){
    const r=distance*Math.cos(pitch);
    camera.position.set(Math.cos(angle)*r,Math.sin(angle)*r,Math.sin(pitch)*distance).applyQuaternion(orientation).add(aim);
    camera.up.set(0,0,1).applyQuaternion(orientation);
    camera.lookAt(aim);
  }
  camera.up.set(0,0,1);
  canvas.onpointerdown=e=>canvas.setPointerCapture(e.pointerId);
  canvas.onpointermove=e=>{
    if(!canvas.hasPointerCapture(e.pointerId))return;
    angle-=e.movementX*.007;pitch=T.MathUtils.clamp(pitch+e.movementY*.007,.02,1.5);
    update();
  };
  canvas.onwheel=e=>{
    e.preventDefault();
    distance=T.MathUtils.clamp(distance*Math.exp(e.deltaY*.001),.32,camera.far*.85);
    update();
  };
  update();
  return {
    reset(d,many,close){
      orientation.identity();aim.set(0,0,.65);
      distance=close?.66:d;pitch=close?.012:many?.78:.38;angle=close?.10:many?-1.49:.45;update();
    },
    box(transform){aim.setFromMatrixPosition(transform);update();},
    head(transform){
      aim.set(.09,0,.533).applyMatrix4(transform);
      orientation.setFromRotationMatrix(transform);
      update();
    }
  };
}

export async function create(){
  const canvas=document.querySelector('canvas');
  const renderer=new T.WebGLRenderer({canvas,antialias:true,alpha:false,powerPreference:'low-power'});
  renderer.setPixelRatio(Math.min(devicePixelRatio,1.4));
  renderer.shadowMap.enabled=true;renderer.shadowMap.type=T.PCFSoftShadowMap;
  const scene=new T.Scene(),camera=new T.PerspectiveCamera(43,1,.045,670);
  const zoom=orbit(canvas,camera);
  const ground=lights(scene,renderer);
  new ResizeObserver(()=>{
    const {clientWidth:w,clientHeight:h}=canvas;
    renderer.setSize(w,h,false);camera.aspect=w/h;camera.updateProjectionMatrix();
  }).observe(canvas);
  const [gltf,rig,stock]=await Promise.all([new GLTFLoader().loadAsync('./robot.glb'),
    fetch('./rig.json').then(r=>r.json()),cartonStock()]);
  stock.environment=studioMap(renderer,true);
  const asset=await buildAsset(gltf.scene,rig.visualization.links);
  let actors,data,n=0,frames=0,mode='fleet',paused=false,frame=0,last=0;
  const lane=get('lane'),slider=get('timeline');
  get('face').hidden=!asset.visor;
  const views=['all','fleet','single','face','box'];
  const focused=()=>mode==='single'||mode==='face'||mode==='box';
  function select(next) {
    mode=next;
    dirty=true;
    lane.hidden=!focused()||n===1;
    get('clip').setAttribute('aria-pressed',String(n===1&&mode==='single'));
    for(const id of views)get(id).setAttribute('aria-pressed',String(id===mode));
    const cols=Math.ceil(Math.sqrt(mode==='all'?n:focused()?1:Math.min(n,16)));
    const size=mode==='box'?1.22:n===1?5.3:cols===1?4.3:cols*5.15;
    scene.fog.density=0.15/size;
    ground.fit(cols);
    zoom.reset(size*Math.max(1,1.2/camera.aspect),cols>1,mode==='face');
  }
  for(const id of views)get(id).onclick=()=>select(id);
  let sound=null,enabled=false,replay=false;
  function restart(){
    frame=0;last=performance.now();dirty=true;
    sound?.replay(replay);pause(false);
  }
  const toggle=get('sound');
  function mute(){
    sound?.dispose();sound=null;enabled=false;
    toggle.textContent='Sound off';
    toggle.setAttribute('aria-pressed','false');
  }
  toggle.onclick=async()=>{
    if(enabled){mute();return;}
    toggle.disabled=true;toggle.textContent='Starting sound…';
    let context;
    try{
      context=new AudioContext();
      await context.resume();
      sound=(await import('./audio.mjs')).enableAudio(context,rig.visualization.links.includes("torso_Link"));
      sound.replay(replay);
      enabled=true;
      toggle.textContent='Sound on';
      toggle.setAttribute('aria-pressed','true');
      if(paused||document.hidden)void context.suspend();
    }catch(error){
      toggle.textContent='Sound off';if(context)void context.close();
      get('error').textContent='Could not enable audio · '+error.message;
    }finally{toggle.disabled=false;}
  };
  window.addEventListener('pagehide',mute);
  document.addEventListener('visibilitychange',()=>sound?.pause(paused||document.hidden));
  const atEnd=()=>replay&&frame>=frames-1;
  const format=seconds=>Math.floor(seconds/60)+':'+(seconds%60).toFixed(1).padStart(4,'0');
  function showClock(){
    const position=atEnd()?frames:frame;
    slider.value=Math.floor(frame);
    const time=format(.02*position)+' / '+format(.02*frames);
    slider.setAttribute('aria-valuetext',time);
    get('timecode').value=time;
    get('play').textContent=!paused?'Pause':atEnd()?'Replay':'Play';
  }
  function pause(value){
    paused=value;dirty=true;
    if(!paused)last=performance.now();
    sound?.pause(value||document.hidden);
    get('pause').textContent=paused?'Resume view':'Pause view';
    if(replay)showClock();
  }
  slider.oninput=()=>{
    frame=Number(slider.value);
    pause(true);
    sound?.replay(replay);
  };
  get('play').onclick=()=>atEnd()?restart():pause(!paused);
  get('pause').onclick=()=>pause(!paused);
  let animationTime=0,dirty=true;
  const invalidate=()=>{dirty=true;};
  for(const event of ['wheel','pointermove'])canvas.addEventListener(event,invalidate);
  lane.addEventListener('change',invalidate);
  slider.addEventListener('input',invalidate);
  new ResizeObserver(invalidate).observe(canvas);
  // A drawing that throws stops the loop and the sound, and shows why.
  const drawFrame=guardedFrame(draw,error=>{sound?.pause(true);showPageError(error);});
  function draw(time){
    requestAnimationFrame(drawFrame);
    if(!data||document.hidden||(paused&&!dirty)||time-last<(mode==='all'&&n>128?60:32))return;
    dirty=false;
    const ms=n===1?20:20*64/frames;
    if(!paused){
      const dt=Math.min(120,time-last);
      frame=data.advance(frame,dt/ms);
      animationTime+=dt/1000;
    }
    last=time;
    if(replay)showClock();
    const count=mode==='all'?n:focused()?1:Math.min(n,16);
    actors.draw(data,frame,camera,canvas.clientHeight,focused()?Number(lane.value):0,
      count,paused?null:sound,animationTime,mode==='face'?zoom.head:null,mode==='box'?zoom.box:null);
    ground.render(camera);
    if(atEnd()&&!paused)pause(true);
  }
  requestAnimationFrame(drawFrame);
  return {
    clear(){data=null;replay=false;paused=false;sound?.replay(false);sound?.pause(true);get('pause').textContent='Pause view';},
    overview(){
      if(mode==='single')restart();
      else select('single');
    },
    paused(){return paused;},
    set(raw,full=false){
      const sample=decode(raw);
      if(!data&&!paused&&!document.hidden)sound?.pause(false);
      if(full||replay!==full)sound?.replay(full);
      replay=full;
      const {n:count,tick}=sample;
      if(data&&count===n&&frames===sample.frames&&!full)data.next(sample);
      else {data=playback(sample);frame=0;}
      frames=sample.frames;
      slider.max=frames-1;
      get('transport').hidden=!full;
      get('pause').hidden=full;
      if(full)pause(true);
      get('all').hidden=false;
      get('all').textContent=count===1?'All worlds':'All '+count.toLocaleString('en-US');
      get('box').hidden=!full;
      get('single').hidden=get('fleet').hidden=count===1;
      if(!actors||actors.capacity<count){
        actors?.dispose();
        actors=fleet(scene,asset,stock,count);
      }
      if(count!==n){
        n=count;
        lane.replaceChildren(...Array.from({length:n},(_,i)=>new Option('World '+(i+1),i)));
        select(n===1?'single':n>16?'all':'fleet');
      }
      toggle.title=full&&asset.visor?'Enable audio before playing to hear the greeting, footsteps and whistle':'Listen to the focused robot or the centre of the group';
      if(full){
        get('single').setAttribute('aria-pressed','false');
        get('clip').setAttribute('aria-pressed',String(mode==='single'));
      }
      return [tick,n,frames];
    }
  };
}
