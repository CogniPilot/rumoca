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
  const enabled=task=>task.available??!!task.phase;
  const preferred=tasks.find(enabled)??tasks[0];
  for(const t of tasks){
    if(!groups.has(t.world))groups.set(t.world,{key:'training-'+t.id,tasks:[]});
    groups.get(t.world).tasks.push(t);
  }
  for(const [name,{key}] of groups)world.add(new Option(name+' · Training',key));
  // Keep existing world and simulation settings intact when switching modes.
  const shortcut=document.createElement('button');
  if(!only){
    shortcut.type='button';shortcut.id='setupTraining';
    shortcut.textContent='Set up training';
    shortcut.className='match';
    const launch=form.querySelector('#launchFleet');
    if(launch)launch.after(shortcut);else form.prepend(shortcut);
    shortcut.onclick=()=>{
      world.value=groups.get(preferred.world).key;
      select();
      method.focus();
    };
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
    button.disabled=!enabled(t);
    const live=['Starting','Training','Stopping','Sizing','attached','training','sizing','ready','stopping'].includes(t.phase);
    button.textContent=button.disabled?'Trainer unavailable':live?'Watch training':'Train';
  }
  function select(event){
    const group=[...groups.values()].find(g=>g.key===world.value);
    label.hidden=note.hidden=section.hidden=!group;
    shortcut.hidden=!!group;
    if(!group){
      for(const [el,wasHidden] of hidden)el.hidden=wasHidden;
      hidden.clear();
      return;
    }
    event?.stopImmediatePropagation();
    for(const el of fields){if(!hidden.has(el))hidden.set(el,el.hidden);el.hidden=true;}
    method.replaceChildren(...group.tasks.map(t=>new Option(t.title+' · '+t.method+' · '+t.engine+(t.reference?' (reference)':''),t.id)));
    method.value=(group.tasks.find(t=>t.id===params.get('choose'))??group.tasks.find(enabled)??group.tasks[0]).id;
    describe();
  }
  method.onchange=describe;
  world.addEventListener('change',select,true);
  form.addEventListener('submit',event=>{
    if(section.hidden)return;
    event.preventDefault();event.stopImmediatePropagation();button.click();
  },true);
  button.onclick=()=>{
    location.assign('/training/?task='+encodeURIComponent(current().id));
  };
  const requested=params.get('choose');
  const chosen=tasks.find(t=>t.id===requested||(requested==='moving-company-carry'&&t.id==='carry'));
  if(only||chosen)world.value=groups.get((chosen??preferred).world).key;
  select();
}
