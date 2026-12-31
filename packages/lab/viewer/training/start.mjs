// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {taskLabel,trainingUrl} from '/library/training.mjs';

const el=id=>document.getElementById(id);

// A library image may stand in for a cold viewer until actual poses arrive.
async function poster(model){
  const library=new URL('/library/catalog.json',location.origin);
  const response=await fetch(library);
  if(!response.ok)return;
  const item=(await response.json()).find(entry=>entry.model===model);
  if(!item?.thumbnail)return;
  const url=new URL(item.thumbnail,library);
  if(url.origin!==location.origin)return;
  const image=new Image();
  image.alt='';
  image.src=url.href;
  await image.decode();
  el('pending').append(image);
}
try{
  const response=await fetch('/api/training/tasks');
  if(!response.ok)throw Error('Training host is unavailable.');
  const tasks=await response.json();
  tasks.sort((a,b)=>Number(!!a.reference)-Number(!!b.reference));
  const id=new URL(location.href).searchParams.get('train');
  const active=tasks.find(task=>task.id===id);
  if(!active||active.available===false)throw Error('This training task is not installed.');
  const {model,method,engine,description,world}=active;
  document.body.dataset.training=id;
  const label=model.split('.').at(-2);
  const link=new URL('/library/?sim=1#entities',location.origin);
  link.searchParams.set('model',model.replace(/^RumPakStd\./,''));
  link.searchParams.set('choose',id);
  const back=el('returnToEntity');
  back.href=link;
  back.textContent='‹ '+(active.name??label);
  back.setAttribute('aria-label','Return to '+(active.name??label)+' setup');
  el('trainingTitle').textContent=world;
  el('inspector').querySelector('h2').textContent=active.name??label;
  document.title=(active.name??label)+' · '+method+' · Rumoca Lab';
  el('method').textContent=(active.reference?'Reference · ':'')+method+'  /  '+engine;
  el('description').textContent=description;
  const choices=tasks.filter(t=>t.model===model);
  if(choices.length>1){
    el('choice').hidden=false;
    el('task').replaceChildren(...choices.map(t=>{
      const option=new Option(taskLabel(t),t.id);
      option.disabled=t.available===false;
      return option;
    }));
    el('task').value=id;
    el('task').onchange=()=>location.assign(trainingUrl(el('task').value));
  }
  if(active.renderer==='carry'){
    if(active.phase==='idle')void poster(model).catch(()=>{});
    await import('./app.mjs');
  }
  else await import('./monitor.mjs');
}catch(err){
  el('error').textContent=err.message;
  el('pending').textContent='Unable to open training';
  el('phase').textContent='Unavailable';
}
