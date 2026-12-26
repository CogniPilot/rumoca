import {openWorld} from './world-view.mjs';
import {beachViews, islandViews} from './harbor-cameras.mjs';
import {enuEulerQuaternion, worldRenderPose, yawOf} from './render-system.mjs';
import {courseRenderFrame} from './regatta-render-system.mjs';
import {oceanLighting} from './ocean-lighting.mjs';
import {numberedFrameQueue} from './frame-queue.mjs';
import {guardedFrame, showPageError} from './frame-errors.mjs';

const $ = id => document.getElementById(id);
const address = new URL(location.href);
const lifetime = new AbortController(), {signal} = lifetime;
const params = address.searchParams;
const agibot=params.get('control')==='agibot';
addEventListener('pagehide', () => lifetime.abort(), {once:true});

function setView(view, camera, pose, time, tide, actor) {
  const [e,n,u] = pose.r;
  const preset = islandViews[camera];
  if (preset) {
    const [,x,y,z,a,b,c] = preset;
    const level=beachViews.has(camera)?tide:0;
    view.set([60+x,56+y,z+level,60+a,56+b,c+level]);
    view.set([0,0,1,52],12);
  } else if(actor){
    const {eye,look,up,fov}=actor.camera(camera);
    view.set([...eye,...look]);
    view.set([...up,fov],12);
  } else {
    const yaw = yawOf(pose.q), east = Math.cos(yaw), north = Math.sin(yaw);
    const helm = camera === 'helm';
    const distance = helm ? -.18 : 7.5, ahead = helm ? 12 : 1.4;
    view.set([e-distance*east,n-distance*north,u+(helm?1.75:3.4),
      e+ahead*east,n+ahead*north,u+(helm?1.75:.95)]);
    view.set([0,0,1,52],12);
  }
  const lighting=oceanLighting($('sky').value,time);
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

function controls() {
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
    $('keys').textContent='W/S walk · A/D turn · V camera · R respawn';
    document.querySelector('h1').textContent='AgiBot A3 Ultra';
  }
  for(const [id,[label]] of Object.entries(islandViews))camera.add(new Option(label,id));
  if([...camera.options].some(o=>o.value===params.get('view')))camera.value=params.get('view');
  if([...sky.options].some(o=>o.value===params.get('sky')))sky.value=params.get('sky');
  for(const [item,key] of [[camera,'view'],[sky,'sky']])item.addEventListener('change',()=>{
    params.set(key,item.value);
    history.replaceState(history.state,'',address);
  },{signal});
  const held=new Set(), throttle=$('throttle'), helm=$('helm');
  for(const [type,update] of [['keydown',key=>held.add(key)],['keyup',key=>held.delete(key)]]){
    addEventListener(type,event=>{
      if(type==='keydown'&&event.target.closest?.('input,select,button'))return;
      if(!['KeyW','KeyA','KeyS','KeyD','ArrowUp','ArrowDown','ArrowLeft','ArrowRight','KeyV','KeyR'].includes(event.code))return;
      update(event.code);
      event.preventDefault();
    },{signal});
  }
  addEventListener('blur',()=>held.clear(),{signal});
  return {camera,held, sample(dt){
    const change=Number(held.has('KeyW'))-Number(held.has('KeyS'));
    if(change)throttle.value=Math.min(1,Math.max(-1,throttle.valueAsNumber+change*dt));
    return [throttle.valueAsNumber,Number(held.has('KeyA'))-Number(held.has('KeyD'))||helm.valueAsNumber];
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
  api.start_ocean('#oceanView',params.get('quality')==='high'?2:1,agibot,manifest);
  return api;
}

async function run() {
  const input=controls();
  const [api, world]=await Promise.all([initializeBevy(),openWorld('whaler',.45,0,1,{signal,warmSolver:false})]);
  if(!world.has('race.render.pose'))throw Error('This Ocean runtime needs the Modelica regatta Render table.');
  document.body.dataset.vesselPose=world.has('render.pose')?'ecs':'archive';
  const actor=agibot?await import('./bevy-ocean-agibot.mjs').then(({openBevyAgiBot})=>openBevyAgiBot({
    api,world,signal,spawn:params.get('spawn'),report(text){$('telemetry').textContent=text;},
  })):null;
  $('status').textContent='Preparing Bevy scenery…';
  const view=new Float32Array(16), entities=new Float64Array(9*11);
  let running=true, prior, steps=0, lastTime;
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
    const dt=Math.min(.075,(now-(prior??now))/1000);
    prior=now;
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
        input.camera.selectedIndex=(input.camera.selectedIndex+1)%input.camera.options.length;
        input.camera.dispatchEvent(new Event('change'));
      }
      if(actions&4){
        if(actor)actor.command('reset');
        else location.reload();
      }
      document.body.dataset.renderFrames=api.ocean_rendered_frames();
    }
    if(ready&&running&&!document.hidden){
      if(actor){
        const cameraKey=input.held.has('KeyV'),resetKey=input.held.has('KeyR');
        if(cameraKey&&!priorCameraKey){
          input.camera.value=input.camera.value==='agibot-fpv'?'agibot':'agibot-fpv';
          input.camera.dispatchEvent(new Event('change'));
        }
        const action=actor.actions.find(({id,keys})=>['forward','backward','left','right'].includes(id)&&keys.some(key=>input.held.has(key)));
        if(resetKey&&!priorResetKey)actor.command('reset');
        else if(action)actor.command(action.id);
        priorCameraKey=cameraKey;
        priorResetKey=resetKey;
      }else{
        const [throttle,helm]=input.sample(dt);
        world.set('throttleLever',throttle);
        world.set('helmLever',helm);
      }
      steps=Math.min(10,steps+dt*100);
      steps-=world.advance(Math.floor(steps));
    }else steps=0;

    const pose=vesselPose(world);
    if(lastTime!==world.time||!ready){
      lastTime=world.time;
      api.ocean_entities(frameEntities(world,pose,entities));
      const [rpm,speed]=world.get('engine');
      const status=Math.round(rpm)+' rpm · '+(1.94384*speed).toFixed(1)+' kn';
      if(!actor&&$('telemetry').textContent!==status)$('telemetry').textContent=status;
      document.body.dataset.simTime=world.time;
    }
    setView(view,input.camera.value,pose,world.time,world.get('boatWater.tide'),actor);
    api.ocean_view(view);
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
