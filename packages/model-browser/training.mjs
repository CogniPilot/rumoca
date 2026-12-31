// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

// Static library builds also carry the pack catalog. Only the local training
// host can mark a task runnable or announce a live session.
export async function discover(){
  for(const url of [new URL('training-tasks.json',import.meta.url),'/api/training/tasks']){
    const response=await fetch(url,{cache:'no-store'}).catch(()=>null);
    if(!response?.ok||!response.headers.get('content-type')?.startsWith('application/json'))continue;
    const tasks=await response.json().catch(()=>null);
    if(Array.isArray(tasks))return tasks.sort((a,b)=>Number(!!a.reference)-Number(!!b.reference));
  }
  return [];
}

const enabled=t=>t.available??!!t.phase;
const live=t=>['Starting','Training','Stopping','Sizing','attached','training','sizing','ready','stopping'].includes(t.phase);

export function preferredTask(tasks) {
  return tasks.find(t=>enabled(t)&&live(t))??tasks.find(t=>enabled(t)&&!t.replayOnly)
    ??tasks.find(enabled)??tasks[0];
}

function launchButton(button,task){
  button.type='button';
  button.disabled=!enabled(task);
  button.textContent=task.replayOnly?'Watch replay':live(task)?'Watch training':'Train';
  button.title=button.disabled?task.reason??'Open the local Lab trainer to run this task.':
    task.world+' · '+taskLabel(task);
  button.onclick=()=>location.assign(trainingUrl(task.id));
}

export async function mountTraining(parent,item) {
  const identity=parent.firstElementChild;
  const tasks=(await discover()).filter(t=>t.model===item.model);
  if(!tasks.length||parent.firstElementChild!==identity)return;
  let form=parent.querySelector('form.configuration');
  if(!form){
    form=document.createElement('form');
    form.className='configuration';
    form.innerHTML='<label class="wide">World<select id="worldType"></select></label>';
    const anchor=parent.querySelector('.thumb')??identity;
    anchor.after(form);
  }
  const world=form.querySelector('#worldType');
  if(!world)return;
  const only=!world.options.length,params=new URL(location.href).searchParams;
  const fields=[...form.children].filter(el=>!el.contains(world));
  const hidden=new Map(),groups=new Map();
  const preferred=preferredTask(tasks);
  for(const t of tasks){
    if(!groups.has(t.world))groups.set(t.world,{key:'training-'+t.id,tasks:[]});
    groups.get(t.world).tasks.push(t);
  }
  for(const [name,{key}] of groups)world.add(new Option(name+' · Training',key));
  // An entity can start training without first changing its simulation world.
  const launch=form.querySelector('#launchFleet');
  if(launch){
    const train=document.createElement('button');
    train.id='trainEntity';
    train.className='match';
    launchButton(train,preferred);
    launch.after(train);
  }
  const section=document.createElement('div');
  section.className='wide actions';
  const label=document.createElement('label'),method=document.createElement('select');
  method.id='trainingMethod';
  label.className='wide';label.append('Training task',method);
  const note=document.createElement('p'),button=document.createElement('button');
  note.className='wide';
  button.type='button';button.className='primary';
  section.append(button);
  form.append(label,note,section);
  const current=()=>tasks.find(t=>t.id===method.value);
  function describe(){
    const t=current();
    note.textContent=t.description+(enabled(t)?'':' '+(t.reason??'Open this library with the local Lab trainer to run this task.'));
    launchButton(button,t);
  }
  function select(event){
    const group=[...groups.values()].find(g=>g.key===world.value);
    label.hidden=note.hidden=section.hidden=!group;
    if(!group){
      for(const [el,wasHidden] of hidden)el.hidden=wasHidden;
      hidden.clear();
      return;
    }
    event?.stopImmediatePropagation();
    for(const el of fields){if(!hidden.has(el))hidden.set(el,el.hidden);el.hidden=true;}
    method.replaceChildren(...group.tasks.map(t=>new Option(taskLabel(t),t.id)));
    method.value=(group.tasks.find(t=>t.id===params.get('choose'))??preferredTask(group.tasks)).id;
    describe();
  }
  method.onchange=describe;
  world.addEventListener('change',select,true);
  form.addEventListener('submit',event=>{
    if(section.hidden)return;
    event.preventDefault();event.stopImmediatePropagation();button.click();
  },true);
  const requested=params.get('choose');
  const chosen=tasks.find(t=>t.id===requested||(requested==='moving-company-carry'&&t.id==='carry'));
  if(only||chosen)world.value=groups.get((chosen??preferred).world).key;
  select();
  if(chosen)method.focus();
}

export function trainingUrl(id){
  return './?sim=1&train='+encodeURIComponent(id)+'#entities';
}

export function taskLabel(task){
  const labels=new Set([task.title,task.method,task.engine].filter(Boolean));
  return [...labels].join(' · ')+(task.reference?' (reference)':'');
}

export async function openTraining(browser){
  const style=document.createElement('link');
  style.rel='stylesheet';
  style.href='/training/style.css';
  const loaded=new Promise((resolve,reject)=>{
    style.onload=resolve;
    style.onerror=()=>reject(Error('The training styles could not be loaded.'));
  });
  document.head.append(style);
  const [response]=await Promise.all([fetch('/training/panel.html'),loaded]);
  if(!response.ok)throw Error('Open this library with the local Rumoca Lab trainer.');
  const template=document.createElement('template');
  template.innerHTML=await response.text();
  if(!template.content.querySelector('#trainingTitle'))throw Error('Training panel unavailable.');
  browser.id='training';
  browser.replaceChildren(template.content);
  await import('/training/start.mjs');
}
