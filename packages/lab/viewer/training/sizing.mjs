// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {durationLabel} from './reward.mjs';

const el=id=>document.getElementById(id);
const format=n=>Math.round(n).toLocaleString('en-US');
const ms=ns=>(ns/1e6).toFixed(2)+' ms';
const percent=value=>(value>0?'+':'')+value.toFixed(1)+'%';

export function budget(state){
  const counts=state.counts??[state.worlds];
  el('length').replaceChildren(...state.lengths.map(n=>new Option(format(n),n)));
  if(state.lengths.includes(state.updates))el('length').value=String(state.updates);
  if(state.planning?.watch===false)el('runMode').value='measure';
  el('count').replaceChildren(...counts.map(n=>new Option(format(n),n)));
  el('worldCount').hidden=counts.length===1;
  if(counts.length>1)el('count').add(new Option('Auto','auto'),0);
  el('count').value=counts.length>1?'auto':String(counts[0]);
}

export const automatic=()=>el('count').value==='auto';
export const watching=()=>el('runMode').value==='watch';

export function primary(state,enabled=true){
  const count=automatic()?(enabled&&state.planning?.watch===watching()?state.recommendation:null):Number(el('count').value);
  el('go').textContent=automatic()&&!count?'Auto size worlds':
    (watching()?(automatic()?'Go':'Train'):'Benchmark')+' · '+format(count)+' worlds';
  return count;
}

export function displayPlan(state,running,automatic){
  const {planning:p,limit,trials=[],sizing,recommendation}=state;
  const display=p&&automatic&&p.watch===(el('runMode').value==='watch');
  el('plan').hidden=!display||(!p.notice&&!p.forecast&&!sizing);
  el('refit').hidden=running||!p?.forecast;
  el('trials').hidden=!display||(!limit&&!trials.length);
  el('limit').textContent=limit||'';
  if(!display)return;
  const {forecast,check,method,notice,fitError,actual,chosen}=p;
  el('planTitle').textContent=forecast?format(forecast.count)+' worlds · '+method+(p.loaded?' cached':' fit'):p.label??'Auto size';
  const fit=fitError==null?'':' · Model selection error '+fitError.toFixed(1)+'%';
  el('planTitle').title=(p.device??'')+fit+(p.loaded?' · Saved profile':'');
  el('forecast').title=forecast?'GPU memory estimate including allowance · '+format(forecast.bytes/1048576)+' MiB':'';
  el('forecast').textContent=forecast?'Predicted '+ms(forecast.nanos)+'/update · '+format(forecast.rate)+' steps/s':'';
  el('validation').textContent=check?'Measured '+ms(check.nanos)+'/update · '+percent(check.error):'';
  const selected=chosen&&trials.findLast(t=>t.count===chosen.count&&t.validation);
  const alternate=selected&&chosen.count!==forecast.count?
    format(chosen.count)+' worlds · '+ms(chosen.nanos)+' predicted · '+ms(selected.nanos)+' measured':'';
  el('actual').textContent=actual?'Training · '+format(actual.count)+' worlds · '+ms(actual.nanos)+' ('+percent(actual.error)+')':alternate;
  el('actual').title=actual?'Warmed update time vs '+ms(p.chosen.nanos)+' predicted for the selected count':'';
  el('notice').textContent=notice??'';
  const list=el('trials').querySelector('ol');
  list.replaceChildren(...trials.map(t=>{
    const item=document.createElement('li'),left=document.createElement('span'),right=document.createElement('span');
    if(t.count===recommendation&&t.validation===trials.some(row=>row.validation))item.className='selected';
    left.textContent=format(t.count)+(t.validation?' · Check':' · Fit');
    right.textContent=format(t.rate);
    item.title=ms(t.nanos)+' per update'+(t.bytes?' · '+format(t.bytes/1048576)+' MiB':'');
    item.append(left,right);return item;
  }));
}

export function probeProgress(state,bar){
  const {planning:p,probeWorlds,probeBudget,completed,wall,stage}=state;
  el('timeLabel').textContent='Sizing time';
  el('worldsLabel').textContent='Probe worlds';
  el('progress').textContent=durationLabel(wall);
  el('percent').textContent=p.steps?'Probe '+p.step+' / '+p.steps:'';
  el('worlds').textContent=probeWorlds?format(probeWorlds):'—';
  el('rateLabel').textContent='Last steps/s';
  el('rate').textContent=state.trials.length?format(state.trials.at(-1).rate):'—';
  el('reward').textContent=el('term').textContent='—';
  el('chart').hidden=true;
  const status=completed?completed+' / '+probeBudget+' updates':state.stageCount?'Stage '+state.stageNumber+' / '+state.stageCount:'';
  el('message').textContent=[stage,status].filter(Boolean).join(' · ');
  if(!p.steps||!p.step)bar.removeAttribute('value');
  else{
    bar.max=p.steps;
    const fraction=probeBudget&&completed?completed/probeBudget:(state.stageNumber??0)/(state.stageCount??1);
    bar.value=Math.min(bar.max,p.step-1+fraction);
  }
}

export function review(state,active){
  el('clock').hidden=active;
  el('worldsLabel').textContent=active?'Best worlds':'Worlds';
  el('reward').parentElement.hidden=el('term').parentElement.hidden=active||state.sizing;
  if(!active)return;
  const selected=state.trials.findLast(row=>row.count===state.recommendation);
  el('phase').textContent='Ready';
  el('worlds').textContent=format(selected.count);
  el('rateLabel').textContent='Checked steps/s';
  el('rate').textContent=format(selected.rate);
  el('chart').hidden=true;
  el('message').textContent='Ready to '+(watching()?'train':'benchmark')+'. Timing probes used fresh copies of the starting policy.';
}
