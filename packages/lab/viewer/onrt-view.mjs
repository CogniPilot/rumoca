import {mountCrtFilter} from './crt-filter.mjs';
import {addSpawnedModel,modelSpawnEffects} from './model-spawn.mjs';
import {createProfiledWorker} from './worker-profile.mjs';
import T from './vendor/three-browser.mjs';
import {createMusicRadio} from './music-radio.mjs';
import {getAppliedPolicy} from './live-training-tasks.mjs';
import {loadInstance} from './fmi3/instance.mjs';
import {sampleTrial,bowGaugeComparison,createWakePlayback} from './onrt-trial.mjs';
import {installOrbit} from './onrt-orbit.mjs';
import {guardedFrame,showPageError} from './frame-errors.mjs';
import {keyboardAxisKey,preferredKeyboardLayout,saveKeyboardLayout} from './keyboard-sticks.mjs';
import {period,wakeStep,waveCutCsv} from './onrt-basin.mjs';
import {
  BasinSettings,BasinDrive,BasinAdvance,TurnGuide,TurnCrossing,PlungerProgram,TrainReadout,
  TrialFrame,TrialValue,ReplayGap,GaugeScale,GaugePoint
} from './gui-charts.mjs';
import {
  basinLayout,basinHeightCode,basinViewport,basinPreset,basinLook,basinFly,basinOrbit,cameraReflection
} from './generated/scene-projections.mjs';

import {loadBasinShip} from './onrt-ship.mjs';
import {loadBasinMaterials} from './onrt-materials.mjs';
import {createFacility} from './onrt-facility.mjs';
import {BasinVertexStage,BasinFragmentStage} from './generated/earth-materials.mjs';
import {createDeckHeightMap} from './onrt-wake-display.mjs';
import {frameQueue} from './frame-queue.mjs';
import {mountWorkerTimingPanel} from './worker-timing-panel.mjs';

const timing=mountWorkerTimingPanel('Model basin',{place:button=>document.querySelector('.basin-heading [role="group"]').append(button),continuous:true});

const $=id=>document.getElementById(id);
const canvas=$('view');
const radio=createMusicRadio($('theme'));
radio.mount();
async function start() {
  mountCrtFilter($('crtFilter'), $('crtOverlay'));
  const renderer=new T.WebGLRenderer({canvas,antialias:true});
  renderer.setPixelRatio(Math.min(devicePixelRatio,1.75));
  const scene=new T.Scene(),camera=new T.PerspectiveCamera(44,1,.025,220);
  const lifetime=new AbortController();
  window.addEventListener('pagehide',event=>{if(!event.persisted)lifetime.abort();},{signal:lifetime.signal});
  const spawnAudio=new Audio();
  spawnAudio.preload='none';
  radio.connectEffects(muted=>{spawnAudio.muted=muted;},lifetime.signal);
  lifetime.signal.addEventListener('abort',()=>spawnAudio.pause(),{once:true});
  const {draw:drawSpawnEffects}=modelSpawnEffects(T,scene,renderer,lifetime.signal,'y',cue=>{
    if(radio.muted||document.hidden)return;
    let volume=100;
    try{volume=Number(localStorage.getItem('ocean_web.effectsVolume')??100);}catch{}
    spawnAudio.volume=.34*Math.min(1,Math.max(0,Number.isFinite(volume)?volume/100:1));
    if(!spawnAudio.volume)return;
    spawnAudio.src=cue.href;
    void spawnAudio.play().catch(error=>{
      if(error.name!=='NotAllowedError'&&error.name!=='AbortError')console.warn('Spawn sound unavailable',error);
    });
  });
  scene.background=new T.Color(0xb8d4dd);
  scene.fog=new T.FogExp2(0xc5cecd,.009);

  renderer.toneMapping=T.ACESFilmicToneMapping;
  // Light from the paired pendant rows, with a small diffuse room bounce.
  scene.add(new T.HemisphereLight(0xe6f0fa,0xaccac2,.45));
  for(const x of [.4,14.5,28.6])for(const z of [-5.6,5.6]){
    const lamp=new T.SpotLight(0xfff4df,245,34,1.17,.65,2);
    lamp.position.set(x,8.35,z);lamp.target.position.set(x,0,z);
    scene.add(lamp,lamp.target);
  }
  const finishes=await loadBasinMaterials(T,renderer);
  const facility=await createFacility(T,scene,finishes);
  const rigControl=$('trackingRig');
  try{rigControl.checked=localStorage.getItem('onrt-tracking-rig')!=='off';}catch{}
  const activeSolids=()=>rigControl.checked?facility.collisionCount:facility.staticCollisionCount;
  const cameraModel=await loadInstance('BasinCamera',{solids:facility.cameraSolids,activeSolids:activeSolids()});
  facility.trackingRig.visible=rigControl.checked;
  rigControl.onchange=()=>{
    facility.trackingRig.visible=rigControl.checked;
    cameraModel.set('activeSolids',activeSolids());
    try{localStorage.setItem('onrt-tracking-rig',rigControl.checked?'on':'off');}catch{}
  };
  // Bake the hall and its bright fixtures once for roughness-filtered specular lighting.
  const reflectionType=renderer.extensions.has('EXT_color_buffer_float')?T.HalfFloatType:T.UnsignedByteType;
  const capture=new T.WebGLCubeRenderTarget(128,{type:reflectionType});
  const probe=new T.CubeCamera(.1,90,capture);probe.position.set(14.5,1.1,0);
  // Only stationary hall finishes belong in the persistent reflection probe.
  facility.trackingRig.visible=false;
  probe.update(renderer,scene);
  facility.trackingRig.visible=rigControl.checked;
  const pmrem=new T.PMREMGenerator(renderer);
  scene.environment=pmrem.fromCubemap(capture.texture).texture;
  capture.dispose();pmrem.dispose();
  const {ship,meshes,rudders,props}=await loadBasinShip(T,finishes.material);addSpawnedModel(scene,ship);
  const propellerMidpoint=props[0].parent.position.clone().lerp(props[1].parent.position,.5);
  const ghost=new T.Group();
  // A depth prepass keeps the technical overlay at one opacity through overlapping
  // hull sections. Exclude the overlay from the physical water reflection.
  const ghostDepth=new T.MeshBasicMaterial({transparent:true,colorWrite:false,depthWrite:true,side:T.DoubleSide});
  const ghostSkin=new T.MeshBasicMaterial({color:0x44e8fc,transparent:true,opacity:.52,depthWrite:false,side:T.DoubleSide});
  ghostDepth.forceSinglePass=ghostSkin.forceSinglePass=true;
  for(const part of ['topsides','house','bottom']){
    const geometry=meshes[part].geometry;
    const depth=new T.Mesh(geometry,ghostDepth),skin=new T.Mesh(geometry,ghostSkin);
    depth.renderOrder=2;skin.renderOrder=3;
    ghost.add(depth,skin);
  }
  const ghostProps=props.map(source=>{
    const mount=source.parent.clone(false),blade=source.clone();
    blade.material=new T.MeshBasicMaterial({color:0x92f5ff,side:T.DoubleSide});
    mount.add(blade);ghost.add(mount);return blade;
  });
  ghost.visible=false;scene.add(ghost);

  const grid=basinLayout();
  const surface=new T.PlaneGeometry(grid.length,grid.width,grid.columns,grid.rows);
  surface.rotateX(-Math.PI/2);
  surface.translate(grid.centreX,0,0);
  const data=new Uint8Array(grid.wakeSize*grid.wakeSize*4);
  const map=new T.DataTexture(data,grid.wakeSize,grid.wakeSize,T.RGBAFormat);
  map.wrapS=map.wrapT=T.RepeatWrapping;map.magFilter=map.minFilter=T.LinearFilter;map.needsUpdate=true;
  const trainData=new Uint8Array(grid.trainSize*4),trainMap=new T.DataTexture(trainData,grid.trainSize,1);
  trainMap.minFilter=trainMap.magFilter=T.LinearFilter;
  function pack(values,bytes,index,range){
    for(let i=0;i<values.length;i++){
      const {high,low}=basinHeightCode(values[i],range);
      bytes[4*i+index*2]=high;bytes[4*i+index*2+1]=low;
    }
  }
  const mirror=new T.PerspectiveCamera(),reflection=new T.WebGLRenderTarget(640,360,{type:reflectionType});
  const mirrorMatrix=new T.Matrix4(),sight=new T.Vector3(),target=new T.Vector3();
  const clipWater=[new T.Plane(new T.Vector3(0,1,0),.001)];
  const deck=createDeckHeightMap(T,meshes.topsides.geometry);
  const uniforms={
    deckMap:{value:deck.texture},deckUv:{value:deck.uv},deckHeight:{value:deck.scale},worldToHull:{value:new T.Matrix4()},
    train:{value:trainMap},mirrored:{value:reflection.texture},mirrorMatrix:{value:mirrorMatrix},field:{value:map},origin:{value:new T.Vector2()},eye:{value:camera.position},
    wave:{value:new T.Vector4()},time:{value:0},amp:{value:0},contours:{value:0},basin:{value:period},heightScale:{value:new T.Vector2(1,1)},frameMix:{value:1}};
  const material=new T.ShaderMaterial({uniforms,side:T.DoubleSide,transparent:true,depthWrite:false,
    vertexShader:BasinVertexStage,fragmentShader:BasinFragmentStage});
  const water=new T.Mesh(surface,material);scene.add(water);
  const {initialNorth,initialSurge,initialRpm,startEast,markEast,markNorth,entryEast,radius:radiusMetres,centerNorth}=TurnGuide({});
  const turnGuide=new T.Group();
  const guideMaterial=new T.MeshBasicMaterial({color:0x43eaf2,side:T.DoubleSide,toneMapped:false});
  // Six triangle pairs of arc followed by a four-pair gap in each dash period.
  const ring=new T.RingGeometry(radiusMetres-.022,radiusMetres+.022,560);
  ring.setIndex(Array.from(ring.index.array).filter((_,i)=>Math.floor(i/6)%10<6));
  const circle=new T.Mesh(ring,guideMaterial);
  circle.rotation.x=-Math.PI/2;circle.position.set(entryEast,0,-centerNorth);
  turnGuide.add(circle);
  const approach=new T.Line(new T.BufferGeometry().setFromPoints([
    new T.Vector3(startEast,0,-initialNorth),new T.Vector3(entryEast,0,-initialNorth)]),
    new T.LineDashedMaterial({color:0x43eaf2,dashSize:.23,gapSize:.15,toneMapped:false}));
  approach.computeLineDistances();turnGuide.add(approach);
  const square=new T.PlaneGeometry(.32,.32);
  for(const [east,north] of [[startEast,initialNorth],[markEast,markNorth]]){
    const marker=new T.Mesh(square,guideMaterial);
    marker.rotation.x=-Math.PI/2;
    marker.position.set(east,.003,-north);
    turnGuide.add(marker);
  }
  turnGuide.position.y=.065;turnGuide.visible=false;scene.add(turnGuide);
  let previousTurn;
  function recordTurn({heading,east,north}){
    if(previousTurn)for(const [halfTurn,id] of [[0,'transfer'],[1,'tactical']]){
      if($(id).textContent!=='—')continue;
      const {crossed,advance,transfer}=TurnCrossing({...previousTurn,heading,east,north,halfTurn});
      if(!crossed)continue;
      if(!halfTurn)$('advance').textContent=advance.toFixed(2);
      $(id).textContent=transfer.toFixed(2);
    }
    previousTurn={lastHeading:heading,lastEast:east,lastNorth:north};
  }
  const pan=new T.Vector3(),flyEye=new T.Vector3(),forward=new T.Vector3();
  const keys=new Set();
  let azimuth,elevation,radius,activeView;

  function recenter(){
    pan.set(0,0,0);keys.clear();
    const view=$('cameraView').value;
    $('cameraHelp').textContent=view==='hall'?'Arrows to fly · R/F up/down · left-drag to look · right-drag to pan · V changes view':'Left-drag to orbit · right-drag to pan · scroll to zoom · V changes view';
    const preset=basinPreset(+(view==='ship'),+(view==='props'),+(view==='generator'),+($('mode').value==='turn'),innerWidth);
    ({azimuth,elevation,radius}=preset);
    flyEye.set(preset.eyeX,preset.eyeY,preset.eyeZ);
  }
  activeView=$('cameraView').value;
  $('cameraView').onchange=()=>{
    activeView=$('cameraView').value;recenter();
    $('cameraView').blur();
  };
  $('recenter').onclick=recenter;recenter();
  function look(dx,dy,factor){
    const view=basinLook(+(activeView==='hall'),+(activeView==='props'),azimuth,elevation,radius,dx,dy,factor);
    azimuth=view.yaw;elevation=view.pitch;radius=view.distance;
    if(view.travel)pan.addScaledVector(camera.getWorldDirection(forward),view.travel);
  }
  installOrbit(canvas,camera,pan,()=>radius,(dx,dy)=>look(dx,dy,1),factor=>look(0,0,factor),()=>{});
  let worker,ready=false,busy=false,state,tile,playback,uploadedLeft,uploadedRight,accum=0,last=performance.now(),failed=false;
  const {startSeconds}=BasinSettings({});
  let generatorStart=startSeconds,program={},trial,gauge,readoutTick=-1;
  const replayMode=()=>$('mode').value==='iihr';
  const requestedRun=new URLSearchParams(location.search).get('run');
  $('mode').value=Array.from($('mode').options).some(o=>o.value===requestedRun)?requestedRun:'iihr';
  $('generate').onclick=()=>{
    if(!ready||!state)return;
    for(const id of ['frequency','stroke','cycles','ramp'])if(!$(id).reportValidity())return;
    generatorStart=state.time;
    const generatorFrequency=+$('frequency').value;
    const {stroke:generatorStroke,stopSeconds:generatorStop}=PlungerProgram({hz:generatorFrequency,strokeMM:+$('stroke').value});
    program={generatorFrequency,generatorStroke,generatorCycles:+$('cycles').value,
      generatorRampCycles:+$('ramp').value,generatorStop};
    $('generate').disabled=true;
  };
  $('frequency').oninput=()=>{
    const hz=+$('frequency').value;
    if(hz>0)$('stroke').max=PlungerProgram({hz,strokeMM:+$('stroke').value}).limitMM;
  };
  $('stopTrain').onclick=()=>{if(state){program.generatorStop=state.time;$('stopTrain').disabled=true;}};
  function inputs(){
    const mode=$('mode').value,waves=$('waves').value;
    const drive=BasinDrive({turning:+(mode==='turn'),towing:+(mode==='tow'),shaft:+$('shaft').value,
      rudder:+$('helm').value,speed:+$('towSpeed').value,calm:+(waves==='calm'),degrees:+waves||0,
      startSeconds:generatorStart});
    return {...program,...drive};
  }
  function labels() {
    const s=inputs();$('towControl').hidden=!s.tow;$('towLabel').value=s.towSpeed.toFixed(2)+' m/s';$('shaftLabel').value=Math.round(s.shaftDemand)+' rpm';
    $('helmLabel').value=s.helm===0?'Amidships':Math.abs(s.helm)+'° '+(s.helm>0?'port':'starboard');
  }
  let rateStart,rateTime,rateText='';
  document.addEventListener('visibilitychange',()=>{rateStart=undefined;rateText='';});
  function fail(message){failed=true;ready=false;$('readout').textContent='Basin stopped · '+message;worker?.terminate();}
  function reset(){
    const replay=replayMode(),turn=$('mode').value==='turn';
    if(turn&&!turnGuide.visible&&activeView==='hall')recenter();
    previousTurn=undefined;turnGuide.visible=turn;$('turnPanel').hidden=!turn;
    for(const id of ['advance','transfer','tactical'])$(id).textContent='—';
    trial=gauge=undefined;readoutTick=-1;
    for(const id of ['gaugeTrace','simTrace'])$(id).removeAttribute('points');
    for(const id of ['measuredValue','computedValue','gaugeRange','gaugeError'])$(id).textContent='';
    ship.visible=false;ghost.visible=false;uniforms.amp.value=0;
    $('comparison').hidden=!replay;$('manual').hidden=replay||turn;$('generatorControl').hidden=replay||turn;
    $('trackGap').textContent=$('heaveGap').textContent=$('rpmHistory').textContent='';
    worker?.terminate();ready=busy=failed=false;state=tile=uploadedLeft=uploadedRight=null;accum=0;playback=createWakePlayback(wakeStep);
    rateStart=undefined;rateText='';
    generatorStart=startSeconds;program={};$('stopTrain').disabled=true;
    $('generate').disabled=true;$('generatorStatus').textContent='Ready';
    const {high,low}=basinHeightCode(0,.5);
    for(let i=0;i<grid.trainSize;i++)trainData.set([high,low,high,low],4*i);
    trainMap.needsUpdate=true;facility.update(0,0,0);
    map.image.data.fill(0);uniforms.heightScale.value.set(0,0);map.needsUpdate=true;keys.clear();
    $('save').disabled=true;$('readout').textContent='Loading vessel and wave solver…';
    for(const id of ['shaft','helm','design','center'])$(id).disabled=$('mode').value==='tow';
    labels();worker=createProfiledWorker(new URL('./onrt-worker.mjs',import.meta.url),"Wave basin");
    worker.onerror=e=>fail(e.message);
    worker.onmessage=({data})=>{
      if(data.error){fail(data.error);return;}
      if(turn&&data.frames)for(const {state} of data.frames)recordTurn(state);
      if(data.ready){
        if(data.trial){
          gauge=bowGaugeComparison(data.trial.rows);
          gauge.append(data.first.state);
        }
        trial=data.trial;playback.append([data.first]);ready=true;last=performance.now();return;
      }
      busy=false;
      if(!data.frames.every(frame=>Number.isFinite(frame.state.surge))){fail('Non-finite state');return;}
      if(gauge)for(const {state} of data.frames)gauge.append(state);
      playback.append(data.frames);
      ({state,tile}=data.frames.at(-1));
      $('save').disabled=false;
      const {active,driving,canStop,remaining,travelMM,bearing}=TrainReadout({
        seconds:state.time,startSeconds:generatorStart,stopSeconds:program.generatorStop??0,
        trainDuration:state.trainDuration,driveDuration:state.driveDuration,
        plungerTravel:state.plungerTravel,heading:state.heading});
      $('generate').disabled=!!active;
      $('stopTrain').disabled=!canStop;
      $('generatorStatus').textContent=!active?'Ready':driving?
        program.generatorFrequency+' Hz · plunger '+travelMM+' mm':
        'Waves crossing basin · '+remaining+' s remaining';
      const now=performance.now();
      if(rateStart===undefined){rateStart=now;rateTime=state.time;}
      if(now-rateStart>=1000){
        rateText='  ·  '+((state.time-rateTime)*1000/(now-rateStart)).toFixed(2)+'× realtime';
        rateStart=now;rateTime=state.time;
      }
      if(trial)return;
      $('readout').textContent=state.surge.toFixed(2)+' m/s  ·  '+state.rpm.toFixed(0)+' rpm  ·  '+state.time.toFixed(1)+' s'+rateText+'\n'+
        'E '+state.east.toFixed(2)+' m  ·  N '+state.north.toFixed(2)+' m  ·  '+bearing+'°T';
    };
    worker.postMessage({type:'init',trial:replay,inputs:turn?{...inputs(),initialNorth,initialSurge,initialRpm}:inputs()});
  }

  $('mode').onchange=()=>{
    const url=new URL(location.href);
    url.searchParams.set('run',$('mode').value);
    history.replaceState(null,'',url);$('mode').blur();reset();
  };$('waves').onchange=reset;$('reset').onclick=reset;
  $('towSpeed').oninput=$('shaft').oninput=$('helm').oninput=labels;
  $('design').onclick=()=>{$('shaft').value=initialRpm;labels();};
  $('center').onclick=()=>{$('helm').value=0;labels();};
  $('save').onclick=()=>{
    if(!state||!tile)return;
    const url=URL.createObjectURL(new Blob([waveCutCsv(state,tile)],{type:'text/csv'}));
    const a=document.createElement('a');a.download='onrt-wave-cuts.csv';a.href=url;a.click();setTimeout(()=>URL.revokeObjectURL(url),1000);
  };
  const layout=$('keyLayout');
  layout.value=preferredKeyboardLayout();
  layout.onchange=()=>{keys.clear();saveKeyboardLayout(layout.value);layout.blur();};
  window.addEventListener('keydown',e=>{
    if(e.altKey||e.ctrlKey||e.metaKey||e.target.matches?.('input,textarea,[contenteditable=true]'))return;
    if(e.code==='KeyV'){
      if(!e.repeat){const menu=$('cameraView');menu.selectedIndex=(menu.selectedIndex+1)%menu.length;menu.dispatchEvent(new Event('change'));}
      e.preventDefault();return;
    }
    if(e.code==='Home'){e.preventDefault();recenter();return;}
    if(e.target.tagName==='SELECT')return;
    if(activeView==='hall'&&['KeyR','KeyF','ArrowUp','ArrowDown','ArrowLeft','ArrowRight'].includes(e.code)){
      e.preventDefault();keys.add(e.code);return;
    }
    if(!keyboardAxisKey(e.code,layout.value,'motorboat')||e.target.tagName==='SELECT'||e.ctrlKey||e.metaKey||e.altKey)return;
    e.preventDefault();keys.add(e.code);
  });
  window.addEventListener('keyup',e=>keys.delete(e.code));window.addEventListener('blur',()=>keys.clear());
  function drawGauge(time,measured,computed){
    const rows=trial.rows,samples=gauge.samples;
    const {cutoff,cursor}=GaugeScale({peak:0,seconds:time,stopSeconds:trial.end});
    let count=samples.length;
    while(count && samples[count-1].time>cutoff)count--;
    const shown=samples.slice(0,count);
    const peak=Math.max(...rows.map(r=>Math.abs(r.gauge)),...shown.map(r=>Math.abs(r.value)));
    const {span}=GaugeScale({peak,seconds:time,stopSeconds:trial.end});
    function point(seconds,height){
      const {x,y}=GaugePoint({seconds,stopSeconds:trial.end,height,span});
      return x.toFixed(2)+','+y.toFixed(2);
    }
    $('gaugeTrace').setAttribute('points',rows.map(r=>point(r.time,r.gauge)).join(' '));
    $('simTrace').setAttribute('points',shown.map(r=>point(r.time,r.value)).join(' '));
    for(const attr of ['x1','x2'])$('gaugeCursor').setAttribute(attr,cursor);
    $('measuredValue').textContent='IIHR '+(1000*measured).toFixed(1)+' mm';
    $('computedValue').textContent='Sim '+(1000*computed).toFixed(1)+' mm';
    $('gaugeRange').textContent='±'+span+' mm · 0–'+trial.end.toFixed(2)+' s';
    $('gaugeError').textContent=count?'RMSE '+(1000*shown.at(-1).rmse).toFixed(1)+' mm · '+count+' samples':'';
  }
  $('comparison').ontoggle=()=>{readoutTick=-1;};
  const frames=frameQueue(renderer.getContext());
  function frame(now){timing.draw(()=>drawFrame(now));}
  function drawFrame(now) {
    const {dt,steps,remainder,shaftDelta,helmDelta}=BasinAdvance({elapsed:(now-last)*.001,
      prior:accum,ready:+(ready&&!failed),busy:+busy,replay:+!!(trial&&state),
      seconds:state?.time??0,stopSeconds:trial?.end??0});
    last=now;accum=remainder;
    const viewport=basinViewport(innerWidth,innerHeight,renderer.getPixelRatio());
    if(canvas.width!==viewport.columns||canvas.height!==viewport.rows){
      renderer.setSize(innerWidth,innerHeight,false);camera.aspect=viewport.aspect;
      frames.clear();
      camera.setViewOffset(innerWidth,innerHeight,viewport.offsetX,viewport.offsetY,innerWidth,innerHeight);
      camera.updateProjectionMatrix();
    }
    if(steps){
      const drive=$('mode').value==='drive';
      if(keys.size&&drive){
        const held=(key,arrow)=>Number(keys.has(key)||(activeView!=='hall'&&keys.has(arrow)));
        $('shaft').value=+$('shaft').value+shaftDelta*(held('KeyW','ArrowUp')-held('KeyS','ArrowDown'));
        $('helm').value=+$('helm').value+helmDelta*(held('KeyA','ArrowLeft')-held('KeyD','ArrowRight'));labels();
      }
      busy=true;worker.postMessage({type:'step',steps,inputs:inputs(),policy:drive?getAppliedPolicy('onrt'):null});
    }
    const sample=playback.sample(dt,trial?.end);
    if(sample){
      ship.visible=true;
      const {left,right,mix}=sample;
      if(left!==uploadedLeft||right!==uploadedRight){
        for(const [index,frame] of [left,right].entries()){
          const limit=frame.limit??=frame.display.reduce((peak,h)=>Math.max(peak,Math.abs(h)),grid.minRange);
          uniforms.heightScale.value.setComponent(index,limit);
          pack(frame.state.generatorProfile,trainData,index,.5);
          pack(frame.display,data,index,limit);
        }
        trainMap.needsUpdate=true;map.needsUpdate=true;uploadedLeft=left;uploadedRight=right;
      }
      uniforms.frameMix.value=mix;
      const s=right.state;
      const at=k=>TrialValue({a:left.state[k],b:s[k],mix}).value;
      ship.position.set(at('east'),at('heave'),-at('north'));
      const wave=trial?.initial??inputs(),time=at('time');
      const pose=TrialFrame({replay:+!!trial,seconds:time,plungerTravel:at('plungerTravel'),
        rudder:at('rudder'),propAngle:at('propAngle'),waveAmplitude:wave.waveAmplitude,waveDirection:wave.waveDirection,
        waveNumber:s.waveNumber,waveOmega:s.waveOmega,initialPhase:wave.initialPhase??0});
      facility.update(ship.position.x,ship.position.z,pose.travel);
      ship.rotation.set(at('roll'),at('heading'),at('pitch'),'YZX');
      rudders.forEach(r=>r.rotation.y=pose.blade);
      props[0].rotation.x=pose.port;props[1].rotation.x=pose.starboard;
      ship.updateWorldMatrix(true,false);
      uniforms.worldToHull.value.copy(ship.matrixWorld).invert();
      if(trial){
        const measured=sampleTrial(trial.rows,time);
        ghost.visible=true;
        ghostProps[0].rotation.x=measured('portAngle');ghostProps[1].rotation.x=-measured('starboardAngle');
        ghost.position.set(measured('east'),measured('heave'),-measured('north')-Number($('ghostOffset').value));
        ghost.rotation.set(measured('roll'),measured('heading'),measured('pitch'),'YZX');
        const {finished,tick,separation,heaveMM}=ReplayGap({seconds:time,stopSeconds:trial.end,
          east:at('east'),north:at('north'),heave:at('heave'),measuredEast:measured('east'),
          measuredNorth:measured('north'),measuredHeave:measured('heave')});
        if(tick!==readoutTick){
          readoutTick=tick;
          $('readout').textContent=(finished?'Replay complete · ':'')+time.toFixed(2)+' / '+trial.end.toFixed(2)+' s · '+initialRpm+' rpm · head seas';
          $('trackGap').textContent='Track separation '+separation.toFixed(2)+' m';
          $('heaveGap').textContent='Heave Δ '+(heaveMM>=0?'+':'')+heaveMM.toFixed(0)+' mm';
          if($('comparison').open)drawGauge(time,measured('gauge'),at('bowGauge'));
          $('rpmHistory').textContent='Recorded shafts (P/S) '+Math.round(measured('portRpm'))+' / '+Math.round(measured('starboardRpm'))+' rpm';
        }
      }
      uniforms.time.value=time;uniforms.amp.value=wave.waveAmplitude;
      uniforms.wave.value.set(pose.ke,pose.kn,s.waveOmega,wave.initialPhase??0);
    }
    uniforms.origin.value.set(ship.position.x,-ship.position.z);
    uniforms.contours.value=Number($('contours').checked);
    const view=$('cameraView').value;
    if(view==='hall'){
      const key=(plus,minus)=>Number(keys.has(plus))-Number(keys.has(minus));
      const fly=basinFly(azimuth,elevation,radius,key('ArrowUp','ArrowDown'),key('ArrowRight','ArrowLeft'),
        key('KeyR','KeyF'),dt,flyEye.x,flyEye.y,flyEye.z,pan.x,pan.y,pan.z);
      pan.set(0,0,0);
      cameraModel.set('previous',flyEye.toArray());cameraModel.set('desired',[fly.goalX,fly.goalY,fly.goalZ]);
      cameraModel.set('boat',[ship.position.x,ship.position.y,ship.position.z,ship.rotation.y]);
      cameraModel.set('carrier',[facility.bridge.position.x,facility.trolley.position.z,facility.stroke]);
      flyEye.fromArray(cameraModel.get('position'));camera.position.copy(flyEye);
      target.set(fly.lookX,fly.lookY,fly.lookZ).add(flyEye);
    }else{
      if(view==='props')ship.localToWorld(target.copy(propellerMidpoint));
      const orbit=basinOrbit(+(view==='ship'),+(view==='props'),+(view==='generator'),+ghost.visible,
        azimuth,elevation,radius,pan.x,pan.y,pan.z,ship.position.x,ship.position.z,
        ghost.position.x,ghost.position.y,ghost.position.z,target.x,target.y,target.z);
      target.set(orbit.targetX,orbit.targetY,orbit.targetZ);
      camera.position.set(orbit.eyeX,orbit.eyeY,orbit.eyeZ);
    }
    camera.lookAt(target);camera.updateMatrixWorld();
    if(frames.ready()){draw(now);frames.submitted();}
    requestAnimationFrame(tick);
  }
  const tick=guardedFrame(frame);
  function draw(now){
    if(camera.position.y>0&&!uniforms.contours.value){
      mirror.copy(camera);
      mirror.up.setFromMatrixColumn(camera.matrixWorld,1);
      const reflected=cameraReflection(0,camera.position.y,target.y,mirror.up.y);
      mirror.position.y=reflected.eye;
      sight.copy(target);sight.y=reflected.aim;
      mirror.up.y=reflected.vertical;
      mirror.lookAt(sight);mirror.updateMatrixWorld();
      mirrorMatrix.multiplyMatrices(mirror.projectionMatrix,mirror.matrixWorldInverse);
      const showGhost=ghost.visible,showGuide=turnGuide.visible;ghost.visible=false;turnGuide.visible=false;water.visible=false;renderer.clippingPlanes=clipWater;renderer.setRenderTarget(reflection);
      renderer.render(scene,mirror);renderer.setRenderTarget(null);renderer.clippingPlanes=[];water.visible=true;ghost.visible=showGhost;turnGuide.visible=showGuide;
    }
    drawSpawnEffects(now);
    renderer.render(scene,camera);
  }
  reset();requestAnimationFrame(tick);
}
start().catch(error=>showPageError(error,{title:'The basin could not start'}));
