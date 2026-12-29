// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

// Enable only local task/model pairs advertised by the native launcher.
export async function mountTraining(parent,item) {
  const model={'RumPakStd.Entities.UnitreeG1.Plant':'g1','RumPakStd.Entities.AgibotA3Ultra.Plant':'agibot'}[item.model];
  if(!model)return;
  const identity=parent.firstElementChild;
  const response=await fetch('/api/training/carry/status',{cache:'no-store'}).catch(()=>null);
  if(!response?.ok || !response.headers.get('content-type')?.startsWith('text/tab-separated-values'))return;
  const [phase,,,,,,,,,,robot='g1']=(await response.text()).split('\n')[0].split('\t');
  if(robot!==model)return;
  if(parent.firstElementChild!==identity)return;
  let form=parent.querySelector('form.configuration');
  if(!form) {
    form=document.createElement('form');
    form.className='configuration';
    form.innerHTML='<label class="wide">World<select id="worldType"></select></label>';
    parent.prepend(form);
  }
  const world=form.querySelector('#worldType');
  if(!world)return;
  const id='moving-company-carry';
  const only=!world.options.length;
  world.add(new Option('Moving Company · Box carry',id));
  const panel=document.createElement('div');
  panel.className='actions wide';
  const note=document.createElement('p');
  note.textContent='2 kg box on level ground · CUDA · 600 updates. Auto measures throughput before you start.';
  const button=document.createElement('button');
  button.type='button';
  button.className='primary';
  const watch=['attached','training','sizing','ready','stopping'].includes(phase);
  button.textContent=watch?'Watch training':'Train';
  panel.append(note,button);
  if(phase==='finished'){
    const replay=document.createElement('a');
    replay.href='/training/';
    replay.textContent='View last run';
    panel.append(replay);
  }
  const fields=[...form.children].filter(el=>!el.contains(world));
  const hidden=new Map();
  form.append(panel);
  function select(event) {
    const train=world.value===id;
    panel.hidden=!train;
    if(train) {
      event?.stopImmediatePropagation();
      for(const el of fields){if(!hidden.has(el))hidden.set(el,el.hidden);el.hidden=true;}
    } else {
      for(const [el,wasHidden] of hidden)el.hidden=wasHidden;
      hidden.clear();
    }
  }
  world.addEventListener('change',select,true);
  form.addEventListener('submit',event=>{
    if(world.value!==id)return;
    event.preventDefault();event.stopImmediatePropagation();button.click();
  },true);
  button.onclick=async()=>{
    button.disabled=true;
    if(!watch) {
      const res=await fetch('/api/training/carry/size',{method:'POST',headers:{'X-Rumoca-Lab':'1'}}).catch(()=>null);
      if(!res?.ok && res?.status!==409){
        note.textContent='Could not reach the local trainer. Check the service and try again.';
        button.disabled=false;return;
      }
    }
    location.assign('/training/');
  };
  if(only || new URL(location.href).searchParams.get('choose')===id)world.value=id;
  select();
}
