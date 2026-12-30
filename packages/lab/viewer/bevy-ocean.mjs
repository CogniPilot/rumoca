import {BoatHelm,oceanLegend,OceanFrame,OceanWindow,ShaftLever,StickDemand,graphicsProfile,stickLayouts} from './gui-actions.mjs';
import {acceptsSceneKey,actionForKey,cycleCameraOption} from './presentation-system.mjs';
import {boatReadout} from './keyboard-sticks.mjs';
import {openWorld} from './world-view.mjs';
import {islandViews,islandMount} from './harbor-sites.mjs';
import {cameraVesselMount} from './generated/scene-projections.mjs';
import {enuEulerQuaternion, worldRenderPose, yawOf} from './render-system.mjs';
import {courseRenderFrame} from './regatta-render-system.mjs';
import {illumination} from './weather-model.mjs';
import {numberedFrameQueue} from './frame-queue.mjs';
import {guardedFrame, showPageError} from './frame-errors.mjs';

const $ = id => document.getElementById(id);
const address = new URL(location.href);
const lifetime = new AbortController(), {signal} = lifetime;
const params = address.searchParams;
const agibot=params.get('control')==='agibot';
addEventListener('pagehide', () => lifetime.abort(), {once:true});

function setView(view, camera, pose, time, tide, actor) {
  const preset = Object.hasOwn(islandViews,camera) && islandViews[camera];
  const frame=preset?islandMount(preset,tide):actor?actor.camera(camera):
    cameraVesselMount(...pose.r,yawOf(pose.q),Number(camera==='helm'));
  view.set([frame.eyeE,frame.eyeN,frame.eyeU,frame.aimE,frame.aimN,frame.aimU]);
  view.set([frame.upE,frame.upN,frame.upU,frame.field],12);
  const lighting=illumination($('sky').value,time);
  view.set([...lighting.sun,time,tide,.45],6);
}

function vesselPose(world) {
  const published=worldRenderPose(world);
  if(published)return published;
  const [e,n,u,roll,pitch,yaw] = world.get('boatPose');
  return {r:[e,n,u],q:enuEulerQuaternion(roll,pitch,yaw)};
}

function frameEntities(world, pose, output) {
  output.set([world.get('render.id')?.[0]??0,world.get('render.meshId')?.[0]??1,...pose.r,...pose.q]);
  let used=9;
  const {marks,launch}=courseRenderFrame(world.race);
  for(const {id,mesh,r,q} of [...marks,launch]){
    output.set([id,mesh,...r,...q],used);
    used+=9;
  }
  return output.subarray(0,used);
}

function controls(actor) {
  const camera=$('camera'), sky=$('sky');
  const home=new URL('./',address);
  home.searchParams.set('control',agibot?'agibot':'whaler');
  document.querySelector('[data-ocean-home]').href=home.href;
  const renderer=$('sceneRenderer');
  renderer.value='bevy';
  Promise.all(['surface','ocean'].map(name=>fetch(new URL('./assets/modelica-render/'+name+'.wgsl',import.meta.url),
    {method:'HEAD',signal}))).then(responses=>{
    if(!signal.aborted&&responses.every(response=>response.ok&&!response.headers.get('Content-Type')?.includes('text/html')))
      renderer.add(new Option('Modelica (WebGPU)','modelica'));
  }).catch(()=>{});
  renderer.addEventListener('change',()=>{
    if(renderer.value==='bevy')return;
    const destination=new URL(home);
    for(const key of ['view','gui','spawn','quality','sky']){
      if(params.has(key))destination.searchParams.set(key,params.get(key));
    }
    destination.searchParams.set('renderer',renderer.value);
    location.assign(destination);
  },{signal});
  if(agibot){
    camera.replaceChildren(new Option('AgiBot orbit','agibot'),new Option('AgiBot FPV','agibot-fpv'));
    $('helmControls').hidden=true;
    $('keys').textContent=oceanLegend.walkKeys+' · '+oceanLegend.resetHint;
    document.querySelector('h1').textContent='AgiBot A3 Ultra';
  }
  for(const [id,{label}] of Object.entries(islandViews))camera.add(new Option(label,id));
  if([...camera.options].some(o=>o.value===params.get('view')))camera.value=params.get('view');
  if([...sky.options].some(o=>o.value===params.get('sky')))sky.value=params.get('sky');
  for(const [item,key] of [[camera,'view'],[sky,'sky']])item.addEventListener('change',()=>{
    params.set(key,item.value);
    history.replaceState(history.state,'',address);
  },{signal});
  const held=new Set(), throttle=$('throttle'), helm=$('helm');
  const {throttle:[forward,reverse],yaw:[port,starboard]}=stickLayouts.get('motorboat').axes;
  const keys=new Set(actor?actor.actions.flatMap(action=>action.keys).concat(oceanLegend.resetKey):[forward,reverse,port,starboard]);
  for(const [type,update] of [['keydown',key=>held.add(key)],['keyup',key=>held.delete(key)]]){
    addEventListener(type,event=>{
      if(!keys.has(event.code)||(type==='keydown'&&!acceptsSceneKey(event)))return;
      update(event.code);
      event.preventDefault();
    },{signal});
  }
  addEventListener('blur',()=>held.clear(),{signal});
  const down=key=>Number(held.has(key));
  return {camera,held,sample(elapsed){
    const {command}=ShaftLever({forwardKey:down(forward),reverseKey:down(reverse),forwardAxis:0,reverseAxis:0,
      fast:0,fine:0,enabled:1,leverHeld:0,leverPercent:0,retained:1,position:throttle.valueAsNumber,elapsed});
    throttle.value=command;
    const yaw=StickDemand({keyPositive:down(port),keyNegative:down(starboard),analogPositive:0,analogNegative:0,gain:1}).demand;
    const {steering}=BoatHelm({throttle:throttle.valueAsNumber,yaw,wheel:helm.valueAsNumber,away:0,tender:1,auxiliary:0});
    return [throttle.valueAsNumber,steering];
  }};
}

async function initializeBevy() {
  if(!navigator.gpu)throw Error('This Bevy scene needs WebGPU.');
  const bundle=new URL('./assets/bevy-hud/ocean/bevy_ocean.js',import.meta.url);
  const [api,manifest]=await Promise.all([import(bundle.href),
    fetch(new URL('manifest.json',bundle),{signal}).then(response=>{
      if(!response.ok)throw Error('The Ocean visualization manifest is unavailable.');
      return response.text();
    })]);
  await api.default();
  signal.throwIfAborted();
  api.start_ocean('#oceanView',graphicsProfile(params.get('quality')).surfaceSamples,agibot,manifest);
  return api;
}

async function run() {
  const [api, world]=await Promise.all([initializeBevy(),openWorld('whaler',.45,0,1,{signal,warmSolver:false})]);
  const sampler=new api.WaterSampler();
  signal.addEventListener('abort',()=>sampler.free(),{once:true});
  if(!world.has('race.render.pose'))throw Error('This Ocean runtime needs the Modelica regatta Render table.');
  document.body.dataset.vesselPose=world.has('render.pose')?'ecs':'archive';
  const actor=agibot?await import('./bevy-ocean-agibot.mjs').then(({openBevyAgiBot})=>openBevyAgiBot({
    api,world,signal,spawn:params.get('spawn'),report(text){$('telemetry').textContent=text;},
  })):null;
  const input=controls(actor);
  $('status').textContent='Preparing Bevy scenery…';
  const view=new Float32Array(16), entities=new Float64Array(9*11);
  let running=true, prior, pending=0, lastTime;
  let loaded,lastHud;
  const hud=$('guiManager');
  hud.value=params.get('gui')==='bevy'&&api.ocean_hud?'bevy':'html';
  hud.closest('label').hidden=!api.ocean_hud;
  hud.addEventListener('change',()=>{
    params.set('gui',hud.value);
    history.replaceState(history.state,'',address);
  },{signal});
  const frames=numberedFrameQueue(api.ocean_finished_frame);
  // A resized canvas is blank, so its next frame is always drawn.
  addEventListener('resize',frames.clear,{signal});
  let priorCameraKey=false,priorResetKey=false;
  $('pause').addEventListener('click',()=>{
    running=!running;
    if(!running)world.clearQueued();
    actor?.setPaused(!running);
    $('pause').textContent=running?'Pause':'Resume';
  },{signal});

  function requestFrame() {
    if(signal.aborted||!frames.ready())return;
    try{frames.submitted(api.ocean_draw());}catch(error){fail(error);}
  }

  function draw(now) {
    if(signal.aborted)return;
    const error=api.ocean_error();
    if(error)throw Error(error);
    const ready=api.ocean_ready();
    if(!ready&&api.ocean_loaded_assets){
      const count=api.ocean_loaded_assets();
      if(loaded!==count){
        loaded=count;
        $('status').textContent='Preparing Bevy scenery ('+loaded+'/'+(actor?5:4)+')…';
      }
    }
    if(ready&&!document.body.dataset.ready){
      document.body.dataset.ready='true';
      $('startup').hidden=true;
      $('controls').inert=false;
      $('oceanView').focus({preventScroll:true});
    }
    if(ready&&api.ocean_hud){
      const bevy=hud.value==='bevy';
      const text=$('telemetry').textContent;
      const key=(bevy?'bevy':'html')+text;
      if(lastHud!==key){
        lastHud=key;
        api.ocean_hud(bevy,bevy?text:undefined);
        document.querySelector('header').hidden=bevy;
      }
      const actions=api.ocean_hud_actions();
      if(actions&1)$('pause').click();
      if(actions&2){
        cycleCameraOption(input.camera,Array.from(input.camera.options,option=>option.value));
      }
      if(actions&4){
        if(actor)actor.command('reset');
        else location.reload();
      }
      document.body.dataset.renderFrames=api.ocean_rendered_frames();
    }
    const clock=OceanFrame({now,prior:prior??now,ready:Number(ready),running:Number(running),hidden:Number(document.hidden),
      pending,rate:1,online:0,sailing:0,split:0,preview:1,catchUp:0});
    prior=now;
    if(clock.active){
      if(actor){
        const cameraKey=Array.from(input.held).some(key=>actionForKey(actor.actions,key)==='cycleCamera');
        const resetKey=input.held.has(oceanLegend.resetKey);
        if(cameraKey&&!priorCameraKey)cycleCameraOption(input.camera,['agibot','agibot-fpv']);
        const action=actor.actions.find(({id,keys})=>id!=='cycleCamera'&&keys.some(key=>input.held.has(key)));
        if(resetKey&&!priorResetKey)actor.command('reset');
        else if(action)actor.command(action.id);
        priorCameraKey=cameraKey;
        priorResetKey=resetKey;
      }else{
        const [throttle,helm]=input.sample(clock.elapsed);
        world.set('throttleLever',throttle);
        world.set('helmLever',helm);
      }
      pending=OceanWindow({pending:clock.budget,accepted:world.advance(clock.ticks),
        step:clock.step,limit:0,online:0}).remainder;
    }else pending=clock.budget;

    const pose=vesselPose(world);
    if(lastTime!==world.time||!ready){
      lastTime=world.time;
      api.ocean_entities(frameEntities(world,pose,entities));
      if(!actor){
        const [rpm,speed]=world.get('engine');
        const status=boatReadout(rpm,speed,world.get('starterRemaining')??0);
        if($('telemetry').textContent!==status)$('telemetry').textContent=status;
      }
      document.body.dataset.simTime=world.time;
    }
    setView(view,input.camera.value,pose,world.time,world.get('boatWater.tide'),actor);
    const surface=world.waterFrame();
    api.ocean_view(view,surface.observe(sampler),surface.wind.x,surface.wind.y);
    // Asked during an animation callback, winit would put off to the next one the
    // update it is about to make. A timer runs after this frame's callbacks.
    setTimeout(requestFrame);
    requestAnimationFrame(next);
  }
  const next=guardedFrame(draw,fail);
  draw(performance.now());
}

function fail(error) {
  if(signal.aborted)return;
  $('startup').hidden=true;
  lifetime.abort();
  showPageError(error);
}
addEventListener('error',event=>{if(!document.body.dataset.ready)fail(event.error??Error(event.message));},{signal});
void run().catch(fail);
