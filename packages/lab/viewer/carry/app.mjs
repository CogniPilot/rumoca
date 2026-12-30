// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {rewards,minutes} from './reward.mjs';

const get=id=>document.getElementById(id);
const fmt=n=>Number(n).toLocaleString('en-US',{maximumFractionDigits:0});
const endpoint='/api/training/carry/';
const nav=document.querySelector('nav'),details=get('trials');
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
policy.onchange=selected;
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
for(const id of ['size','go','stop','watch'])get(id).onclick=async()=>{
  if(pending)return;
  pending=true;
  try {
    get('error').textContent='';
    const res=await fetch(endpoint+id+'?id='+encodeURIComponent(policy.value),{method:'POST',headers:{'X-Rumoca-Lab':'1'}});
    if(!res.ok)throw Error('The trainer state changed. Refresh and try again.');
  } catch(error) {get('error').textContent=error.message;}
  finally{pending=false;}
};

async function readings(rows) {
  const [mode,n,total,poses,message,generation,clip,source,recommended,limit,robot]=rows[0];
  document.querySelector('aside h2').textContent=robot==='agibot'?'AgiBot A3 Ultra':'Unitree G1';
  if(robot==='agibot'){
    document.title='AgiBot A3 Ultra · Moving Company · Rumoca Lab';
    document.querySelector('header a').href='/library/?sim=1&model=Entities.AgibotA3Ultra.Plant&choose=moving-company-carry#entities';
  }
  const [update,elapsed,rate,reward,term]=rows[1].map(Number);
  const state=mode+'-'+generation;
  if(lastPhase!==state){
    lastPhase=state;
    full=clip==='1';
    if(!first)view?.clear();
    if(['idle','finished','ready','replay','error'].includes(mode))void policies(first&&source?source:undefined);
    first=false;
  }
  get('policies').hidden=!['idle','finished','ready','replay','error'].includes(mode);
  get('limit').textContent=limit||'';
  get('clip').hidden=clip!=='1';
  if(!full)get('clip').setAttribute('aria-pressed','false');
  get('clip').textContent='Full carry';
  const measuring=mode==='sizing'||mode==='ready';
  const preview=mode==='idle'&&message.startsWith('Preview');
  get('phase').textContent=preview?'Preview · not training':({attached:'Training',sizing:'Auto sizing',ready:'Ready',finished:'Completed'})[mode]??mode;
  get('worlds').textContent=mode==='replay'&&rate?fmt(rate*elapsed/64):Number(n)?fmt(n):'—';
  const trials=rows.slice(2).filter(row=>row.length===2&&row[0]!=='reward');
  const selectedRate=mode==='ready'&&trials.find(t=>t[0]===n)?.[1];
  get('rate').textContent=selectedRate?fmt(selectedRate):rate?fmt(rate):'—';
  const samples=await rewardChart(rows,[state,n,update].join('-'));
  const duration=samples.at(-1)?.seconds;
  const recorded=mode==='finished'||mode==='replay';
  if(recorded&&duration&&rate){
    get('rate').textContent=fmt(Math.round(rate*elapsed)*update/duration);
  }
  get('rateLabel').textContent=recorded?'Avg steps/s':'Steps/s';
  get('chart').hidden=!duration;
  get('term').textContent=rate?fmt(term):'—';
  bar.max=measuring?5:Number(total);
  bar.value=update||0;
  bar.hidden=preview||mode==='replay'||mode==='ready';
  get('clock').hidden=mode==='loading'||(!duration&&!['training','attached','sizing','ready'].includes(mode));
  get('timeLabel').textContent=measuring?'Probe time':preview?'Sample time':mode==='replay'?'Time at checkpoint':'Training time';
  get('progress').textContent=minutes(duration||0);
  get('percent').textContent=mode==='ready'?'Best rate':bar.hidden?'':Math.floor(100*bar.value/bar.max)+'%';
  get('message').textContent=preview||['ready','finished','replay'].includes(mode)||message==='Training'?'':message;
  get('size').hidden=!['idle','finished','error','replay'].includes(mode)||(mode==='replay'&&!!Number(recommended));
  get('go').hidden=!['ready','replay'].includes(mode)||!Number(recommended);
  get('go').textContent=Number(recommended)?'Go · '+fmt(recommended)+' worlds':'Go';
  get('stop').hidden=!['sizing','training','loading'].includes(mode);
  details.hidden=!trials.length;

  document.querySelector('ol').replaceChildren(...trials.map(([count,r])=>{
    const li=document.createElement('li');
    li.textContent=fmt(count)+' worlds';
    const value=document.createElement('span');value.textContent=fmt(r);
    li.append(value);
    if(mode==='ready'&&count===n)li.className='selected';
    return li;
  }));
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
      view?.clear();
      key='';
      get('source').textContent='';
      get('pending').firstChild.textContent=mode==='attached'?message:mode==='finished'?'Waiting for the checkpoint replay':message;
    } else if(id!==key && !document.hidden && !view?.paused()) {
      const ticket=serial;
      const res=await fetch(endpoint+(full?'clip':'poses'));
      if(!res.ok)throw Error('Waiting for the next sample');
      const data=await res.arrayBuffer();
      if(!view)view=await (await import('./world.mjs')).create();
      if(ticket!==serial || view.paused())return;
      const [tick,count,frames]=view.set(data,full);
      if(['face','box'].includes(initialView)&&!get(initialView).hidden)get(initialView).click();
      initialView=null;
      get('pending').hidden=true;nav.hidden=false;
      const seconds=(tick?samples.find(p=>p.step===tick):samples.at(-1))?.seconds;
      const title=full?'Policy replay':tick===0?'Checkpoint sample':({
        training:'Training sample',attached:'Training sample',finished:'Final sample',idle:'Recorded sample',replay:'Checkpoint sample'
      })[mode]??'Sizing sample';
      const duration=seconds?minutes(seconds):'';
      get('source').textContent=full
        ?[title,(frames*.02).toFixed(2)+' s',duration?'Trained '+duration:''].filter(Boolean).join(' · ')
        :[title,duration,fmt(count)+' worlds'].filter(Boolean).join(' · ');
      key=id;
      get("error").textContent="";
    }
  } catch(error){get('error').textContent=error.message;}
  finally{setTimeout(poll,900);}
}
poll();
