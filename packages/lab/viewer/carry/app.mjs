// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {rewards,durationLabel} from './reward.mjs';
import {automatic,budget,displayPlan,primary,probeProgress,review,watching} from './sizing.mjs';

const get=id=>document.getElementById(id);
const fmt=n=>Number(n).toLocaleString('en-US',{maximumFractionDigits:0});
const endpoint='/api/training/'+encodeURIComponent(document.body.dataset.training??'carry')+'/';
const nav=document.querySelector('#stage nav');
let plan,lastRows;
const bar=document.querySelector('progress');
const rewardChart=rewards(get('chart'));
let view, key='', pending=false;
let initialView=new URLSearchParams(location.search).get('view');

const policy=get('policy');
let lastList='',lastPhase='',full=false,serial=0,first=true;

function selected(){
  get('policyTools').hidden=get('watch').disabled=!policy.value;
  get('warm').hidden=get('save').hidden=!policy.value;
  get('save').href=endpoint+'download?id='+encodeURIComponent(policy.value);
}
policy.onchange=()=>{selected();updateBudget();};
async function policies(id){
  const res=await fetch(endpoint+'checkpoints');
  if(!res.ok)return;
  const text=await res.text(),current=id??policy.value;
  if(text!==lastList){
    policy.replaceChildren(new Option('From scratch',''));
    for(const line of text.split('\n').filter(Boolean)){
      const [key,label]=line.split('\t');
      policy.add(new Option(label,key));
    }
    lastList=text;
  }
  policy.value=current;
  if(policy.selectedIndex<0)policy.selectedIndex=0;
  selected();
  updateBudget();
}
get('import').onclick=()=>get('file').click();
get('file').onchange=async e=>{
  const file=e.target.files[0];
  if(!file)return;
  e.target.value='';
  try{
    const res=await fetch(endpoint+'upload',{method:'POST',body:file,headers:{'X-Rumoca-Lab':'1'}});
    if(!res.ok)throw Error(await res.text());
    await policies(await res.text());
  }catch(error){get('error').textContent=error.message;}
};
get('all').addEventListener('click',event=>{
  if(!full)return;
  event.stopImmediatePropagation();
  full=false;
  view?.clear();
  key='';serial++;
},true);
get('clip').onclick=()=>{
  if(full){view?.overview();return;}
  full=true;
  view?.clear();
  key='';serial++;
};
function matches(){
  return (!plan.policy&&!policy.value||plan.policy===policy.value)&&Number(get('length').value)===plan.updates;
}

function updateBudget(){
  if(!plan||!lastRows)return;
  const mode=lastRows[0][0];
  const busy=!['idle','finished','ready','replay','error'].includes(mode);
  get('budget').hidden=get('go').hidden=busy;
  get('task').disabled=busy;
  get('stop').hidden=!['sizing','training','loading'].includes(mode);
  const checked=matches()&&plan.planning.watch===watching();
  primary(plan,checked);
  displayPlan(plan,busy,automatic()&&(busy||checked));
  const ready=mode==='ready'&&automatic()&&checked&&!!plan.recommendation;
  if(ready||mode==='sizing')review(plan,ready);
  if(mode==='idle'&&lastRows[0][3]==='0'&&!ready){
    get('message').textContent='';
    get('pending').firstChild.textContent=automatic()?'Auto size checks throughput before training.':'Choose Train to start the selected batch.';
  }
  get('modeNote').textContent=busy||ready?'':automatic()&&!checked?
    'Size this configuration before training.':
    watching()?'Live runs record poses. Use Benchmark for timing.':'Benchmark runs skip pose recording.';
}
get('count').onchange=get('length').onchange=get('runMode').onchange=updateBudget;

for(const id of ['size','refit','go','stop','watch'])get(id).onclick=async()=>{
  if(pending)return;
  pending=true;
  try {
    get('error').textContent='';
    const action=id==='refit'||id==='go'&&!primary(plan,matches())?'size':id;
    const query=new URLSearchParams({id:policy.value,mode:get('runMode').value,updates:get('length').value});
    if(id==='refit')query.set('refresh','1');
    if(!automatic()&&action==='go')query.set('worlds',get('count').value);
    const res=await fetch(endpoint+action+'?'+query,{method:'POST',headers:{'X-Rumoca-Lab':'1'}});
    if(!res.ok)throw Error(await res.text()||'The trainer state changed. Refresh and try again.');
  } catch(error) {get('error').textContent=error.message;}
  finally{pending=false;}
};

async function readings(rows) {
  const [mode,n,total,poses,message,generation,clip]=rows[0];
  const [update,elapsed,rate,reward,term]=rows[1].map(Number);
  const state=mode+'-'+generation;
  if(lastPhase!==state||mode==='sizing'){
    const response=await fetch(endpoint+'plan');
    if(!response.ok)throw Error('Reload Lab to connect to the updated trainer.');
    plan=await response.json();
    if(first)budget(plan);
  }
  lastRows=rows;
  if(lastPhase!==state){
    lastPhase=state;
    full=clip==='1';
    if(!first)view?.clear();
    if(['idle','finished','ready','replay','error'].includes(mode))void policies(first&&mode==='ready'?plan.policy:undefined);
    first=false;
  }
  get('policies').hidden=!['idle','finished','ready','replay','error'].includes(mode);
  review(plan,false);
  get('clip').hidden=clip!=='1';
  if(!full)get('clip').setAttribute('aria-pressed','false');
  get('clip').textContent='Full carry';
  const measuring=mode==='sizing'||mode==='ready';
  const preview=mode==='idle'&&message.startsWith('Preview');
  get('phase').textContent=preview?'Preview · not training':({idle:'Ready',attached:'Training',sizing:'Auto sizing',ready:'Ready',finished:'Completed'})[mode]??mode;
  get('worlds').textContent=mode==='replay'&&rate?fmt(rate*elapsed/64):Number(n)?fmt(n):'—';
  get('rate').textContent=rate?fmt(rate):'—';
  const samples=await rewardChart(rows,[state,n,update].join('-'));
  const duration=samples.at(-1)?.seconds;
  const recorded=mode==='finished'||mode==='replay';
  if(recorded&&duration&&rate){
    get('rate').textContent=fmt(Math.round(rate*elapsed)*update/duration);
  }
  get('rateLabel').textContent=recorded?'Avg steps/s':'Steps/s';
  get('chart').hidden=!duration;
  get('term').textContent=rate?fmt(term):'—';
  bar.max=measuring?plan.probeBudget:Number(total);
  bar.value=update||0;
  bar.hidden=preview||mode==='replay'||mode==='ready';
  get('clock').hidden=mode==='loading'||(!duration&&!['training','attached','sizing','ready'].includes(mode));
  get('timeLabel').textContent=measuring?'Probe time':preview?'Sample time':mode==='replay'?'Time at checkpoint':'Training time';
  get('progress').textContent=durationLabel(duration||0);
  get('percent').textContent=mode==='ready'?'Best rate':bar.hidden?'':Math.floor(100*bar.value/bar.max)+'%';
  get('message').textContent=preview||['ready','finished','replay'].includes(mode)||message==='Training'?'':message;
  updateBudget();
  if(mode==='sizing'){
    bar.hidden=false;
    probeProgress({...plan,completed:update||0},bar);
  }
  return {id:[generation,n,mode,update,full].join('-'),show:poses==='1',message,mode,samples};
}

async function poll() {
  try {
    const status=await fetch(endpoint+'status');
    if(!status.ok)throw Error('Trainer unavailable');
    const rows=(await status.text()).trimEnd().split('\n').map(r=>r.split('\t'));
    if(!rows[1])rows.push([]);
    const {id,show,message,mode,samples}=await readings(rows);
    get('pending').hidden=show && !!view;
    nav.hidden=!get('pending').hidden;
    if(!show){
      get('transport').hidden=true;
      view?.clear();
      key='';
      get('source').textContent='';
      if(mode!=='idle')get('pending').firstChild.textContent=!plan.watch&&['training','finished','ready'].includes(mode)?
        'Benchmark · Recording off':mode==='finished'?'Waiting for the checkpoint replay':message;
    } else if(id!==key && !document.hidden && !view?.paused()) {
      const ticket=serial;
      const res=await fetch(endpoint+(full?'clip':'poses'));
      if(!res.ok)throw Error('Waiting for the next sample');
      const data=await res.arrayBuffer();
      if(!view)view=await (await import('./world.mjs')).create(endpoint);
      if(ticket!==serial || view.paused())return;
      const [tick,count,frames]=view.set(data,full);
      if(['face','box'].includes(initialView)&&!get(initialView).hidden)get(initialView).click();
      initialView=null;
      get('pending').hidden=true;nav.hidden=false;
      const seconds=(tick?samples.find(p=>p.step===tick):samples.at(-1))?.seconds;
      const title=full?'Policy replay':tick===0?'Checkpoint sample':({
        training:'Training sample',attached:'Training sample',finished:'Final sample',idle:'Recorded sample',replay:'Checkpoint sample'
      })[mode]??'Sizing sample';
      const duration=seconds?durationLabel(seconds):'';
      get('source').textContent=full
        ?[title,durationLabel(frames*.02,true),duration?'Trained '+duration:''].filter(Boolean).join(' · ')
        :[title,duration,fmt(count)+' worlds'].filter(Boolean).join(' · ');
      key=id;
      get("error").textContent="";
    }
  } catch(error){get('error').textContent=error.message;}
  finally{setTimeout(poll,900);}
}
poll();
