// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {create} from './articulation.mjs';
import * as sizing from './sizing.mjs';
import {rewards,durationLabel} from './reward.mjs';
import {guardedFrame,showPageError} from './frame-errors.mjs';

const endpoint='/api/training/'+encodeURIComponent(document.body.dataset.training);

const el=id=>document.getElementById(id),buttons=['single','fleet','all'];
const cache=new Map(),loading=new Set();
let state,scene,mode='fleet',running=false,playing=true,follow=true;
let time=0,previous=0,lastStatus='',shown=-1,polling;
const windows=()=>state.evaluation?1:state.history.length;
const frames=()=>state.sizing?0:windows()*state.steps;
const format=n=>Math.round(n).toLocaleString('en-US');
async function request(path,init={}){
  const response=await fetch(endpoint+path,init);
  if(!response.ok)throw Error(await response.text());
  return response;
}
function fail(err){
  el('pending').hidden=true;
  el('error').textContent=err.message;
  console.error(err);
}

let rewardChart,policies;
const {automatic:auto,watching:watch}=sizing;
const choice=()=>auto()?(state.planning?.watch===watch()?state.recommendation:null):Number(el('count').value);

const bar=document.querySelector('progress');
const nav=document.querySelector('#stage nav');
function explain(){
  if(state.readOnly){
    el('modeNote').textContent='Showing '+format(state.worlds)+' recorded worlds. Metrics cover all '+format(state.trainingWorlds)+' worlds.';
    return;
  }
  if(state.sizing){
    el('modeNote').textContent='Each probe starts fresh. Your training run will start only when you choose Go.';
    return;
  }
  if(!running&&auto()){
    const measured=state.trials?.findLast(t=>t.count===choice());
    el('modeNote').textContent=measured?(state.review?'':'Best checked rate · '+format(measured.rate)+' steps/s'):
      'Predict the fastest batch and check it with short training runs.';
    return;
  }
  const watch=running?state.watch:el('runMode').value==='watch';
  el('modeNote').textContent=state.warmStart&&running?'Warm start · '+state.warmStart:watch?'Live runs record poses. Use Benchmark for timing.':
    'Benchmark runs skip pose recording. Timing includes policy updates.';
}
function evaluation(){
  const {stats,detail,note}=state.evaluation;
  el('worlds').textContent=format(state.worlds);
  for(const [i,key] of ['rate','reward','term'].entries()){
    el(key+'Label').textContent=stats[i].label;
    el(key).textContent=stats[i].value;
  }
  el('chart').hidden=true;
  el('clock').title='Recorded simulation time';
  el('timeLabel').textContent='Simulation time';
  el('progress').textContent=durationLabel((frames()-1)*state.dt,true);
  el('percent').textContent='';
  bar.max=frames()-1;
  bar.setAttribute('aria-label','Playback progress');
  el('message').textContent=detail;
  el('modeNote').textContent=note;
}
function chart(){
  if(state.evaluation)return evaluation();
  const ready=state.review&&auto()&&choice();
  sizing.review(state,Boolean(ready));
  if(ready)return;
  if(state.sizing){
    rewardChart([],'sizing',true);
    return sizing.probeProgress(state,bar);
  }
  const {history,summary,updates}=state,worlds=state.trainingWorlds??state.worlds,tail=history.at(-1);
  const elapsed=summary?.seconds??tail?.[0];
  const total=summary?.transitions??frames()*worlds;
  const done=summary?updates:history.length||state.completed||0;
  const startup=running&&!done;
  el('timeLabel').textContent=startup?'Starting':state.phase==='Replay'?'Recorded time':'Training time';
  el('progress').textContent=durationLabel(elapsed??state.wall);
  el('percent').textContent=startup?(state.stageNumber?'Stage '+state.stageNumber+' / '+state.stageCount:''):
    updates?format(done)+' / '+format(updates):'';
  bar.max=startup&&state.stageCount?state.stageCount:Math.max(1,updates);
  if(startup&&!state.stageNumber)bar.removeAttribute('value');else bar.value=startup?state.stageNumber:done;
  el('worlds').textContent=format(worlds);
  el('rateLabel').textContent='Avg steps/s';
  el('rate').textContent=elapsed?format(total/elapsed):'—';
  el('term').textContent=tail?format(tail[2]):'—';
  el('chart').hidden=!history.length;
  const samples=history.map(([t,y],i)=>['reward',i+1,y,t-(history[i-1]?.[0]??0)]);
  rewardChart(samples,[state.run,history.length].join('-'),true);
  const shown=elapsed?format(total)+' steps in '+durationLabel(elapsed,true):'';
  el('message').textContent=shown||state.stage||(running?'Starting learner…':'');
  if(summary?.learning!=null)el('message').textContent+=' · PPO '+durationLabel(summary.learning,true);
}
function view(name){
  mode=name;
  for(const key of buttons)el(key).setAttribute('aria-pressed',key===name);
  el('lane').hidden=mode!=='single';
  scene.view(name,Number(el('lane').value));
  shown=-1;
}
function controls(){
  el('phase').textContent=state.review&&auto()&&choice()?'Ready':state.phase;
  el('go').hidden=el('budget').hidden=!scene||running||!!state.evaluation||!!state.readOnly;
  if(!state.evaluation&&!state.readOnly)sizing.primary(state);
  policies?.show(state,watch(),running);
  el('task').disabled=running;
  sizing.displayPlan(state,running,auto());
  el('transport').hidden=!frames();
  nav.hidden=state.worlds===1||state.sizing||!state.watch&&running;
  el('pause').hidden=el('sound').hidden=true;
  el('playSpeed').hidden=false;
  if(!state.evaluation)explain();
  el('stop').hidden=!running||!!state.readOnly;
  el('stop').disabled=state.phase==='Stopping';
  el('live').hidden=!running;
  el('live').setAttribute('aria-pressed',follow&&playing);
  el('play').textContent=playing?'Pause':time>=frames()-1?'Replay':'Play';
  el('play').disabled=!frames();
  el('timeline').max=Math.max(0,frames()-1);
}
function poll(){
  polling??=fetchStatus().finally(()=>{polling=null;});
  return polling;
}
async function fetchStatus(){
  const next=await (await request('/status')).json();
  if(el('error').textContent==='Failed to fetch')el('error').textContent='';
  if(!scene){
    el('go').disabled=true;
    rewardChart=rewards(el('chart'),next.rewardScale??null);
    if(next.evaluation)mode='single';
    else if(!next.readOnly)sizing.budget(next);
    if(next.policyFormat){
      const {policyControls}=await import('./policies.mjs');
      policies=policyControls(endpoint,request,next.policyFormat,fail);
    }
    scene=await create(next,endpoint+'/mesh');

    el('go').disabled=false;
    el('pending').hidden=true;
  }
  if(state?.worlds!==next.worlds){
    scene.setWorlds(next.worlds);
    el('all').textContent='All '+format(next.worlds);
    const lanes=document.createDocumentFragment();
    for(let i=0;i<next.worlds;i++)lanes.append(new Option('World '+(i+1),i));
    el('lane').replaceChildren(lanes);
    view(mode);
  }
  if(state?.run!==next.run){
    cache.clear();loading.clear();
    time=0;shown=-1;playing=follow=true;
    el('error').textContent='';
  }
  state=next;
  running=['Starting','Training','Stopping','Sizing'].includes(state.phase);
  const key=[state.run,state.phase,frames(),state.stage,state.completed,Math.floor(state.wall??0),
    state.planning?.step,state.trials?.length,state.recommendation,state.limit,state.planning?.actual?.nanos,state.planning?.notice].join('/');
  if(lastStatus!==key){
    if(!lastStatus.startsWith(state.run+'/'+state.phase+'/'))shown=-1;
    lastStatus=key;
    if(state.problem)el('error').textContent=state.problem;
    chart();controls();
  }
  if(!previous){previous=performance.now();requestAnimationFrame(tick);}
}
async function load(i){
  if(i<0||i>=windows()||loading.has(i)||cache.has(i))return;
  const run=state.run;
  loading.add(i);
  try{
    const data=await (await request('/window?run='+run+'&i='+i)).arrayBuffer();
    if(state.run!==run)return;
    if(data.byteLength!==state.steps*state.worlds*(state.q0.length+1)*4)throw Error('Invalid pose packet');
    cache.set(i,new Float32Array(data));
    while(cache.size>12)cache.delete(cache.keys().next().value);
  }catch(err){if(run===state.run)fail(err);}
  finally{if(run===state.run)loading.delete(i);}
}
function draw(now){
  const dt=previous?Math.min(.1,(now-previous)/1000):0;
  previous=now;
  if(!frames()){
    scene.draw(null);
    el('source').textContent=state.sizing?state.planning.label+(state.probeWorlds?' · '+format(state.probeWorlds)+' worlds':''):
      running?state.stage||(state.watch?'Preparing training worlds':'Benchmark · Recording off'):
      state.summary?'Benchmark complete · Recording off':'Reset pose';
  }else{
    const end=frames()-1;
    if(playing){
      if(running&&follow)time=end;
      else if(cache.has(Math.floor(time/state.steps)))time=Math.min(end,time+dt/state.dt*Number(el('playSpeed').value));
    }
    const frame=Math.floor(time),i=Math.floor(frame/state.steps);
    load(i);load(i+1);
    const data=cache.get(i);
    if(data){
      const offset=frame%state.steps*state.worlds*(state.q0.length+1);
      if(shown!==frame){
        shown=frame;
        el('timeline').value=frame;
        el('timecode').textContent=durationLabel(frame*state.dt,true);
        const label=state.evaluation?'Policy replay':(running&&follow&&playing?'Live':'Replay')+' · Update '+(i+1);
        el('source').textContent=label+' · '+
          (mode==='single'?'World '+(1+Number(el('lane').value)):mode==='all'?format(state.worlds)+' worlds':'Group of '+Math.min(16,state.worlds));
        if(state.evaluation)bar.value=frame;
        else rewardChart.select(i);
        scene.draw(data.subarray(offset,offset+state.worlds*(state.q0.length+1)));
      }else scene.draw();
      if(playing&&!running&&frame===end){playing=false;controls();}
    }
  }
  requestAnimationFrame(tick);
}
const tick=guardedFrame(draw,error=>showPageError(error,{title:'The training view stopped',part:true}));
async function command(path){
  el('go').disabled=true;
  try{
    el('error').textContent='';
    await (await request(path,{method:'POST',headers:{'X-Rumoca-Lab':'1'}})).json();
    await polling;
    await poll();
  }catch(err){fail(err);}
  finally{el('go').disabled=false;}
}
el('count').onchange=el('runMode').onchange=()=>{chart();controls();};
el('refit').onclick=()=>command('/size?refresh=1&mode='+el('runMode').value);
el('go').onclick=()=>{
  const count=choice(),mode=el('runMode').value;
  const start=watch()&&policies?policies.argument():'';
  return command(count?'/train?updates='+el('length').value+'&mode='+mode+'&worlds='+count+'&auto='+Number(auto())+start:'/size?mode='+mode);
};
el('stop').onclick=()=>command('/stop');
for(const name of buttons)el(name).onclick=()=>view(name);
el('lane').onchange=()=>view(mode);
el('timeline').oninput=()=>{playing=follow=false;time=Number(el('timeline').value);controls();};
el('play').onclick=()=>{
  if(!playing&&time>=frames()-1)time=0;
  playing=!playing;follow=false;shown=-1;controls();
};
el('live').onclick=()=>{follow=playing=true;shown=-1;controls();};
el('playSpeed').onchange=()=>{follow=false;controls();};
async function refresh(){
  try{await poll();}catch(err){fail(err);if(!scene)el('pending').hidden=true;}
  if(!state?.evaluation)setTimeout(refresh,running?160:1400);
}
refresh();
