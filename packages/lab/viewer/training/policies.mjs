// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

const el=id=>document.getElementById(id);

export function policyControls(endpoint,request,format,fail){
  const select=el('policy'),upload=el('file'),save=el('save');
  let revision='',items=[],generating=false;
  upload.accept='.'+format;
  el('watch').hidden=true;
  el('warm').textContent='Warm start loads the saved policy. Training starts with fresh worlds and optimizer state.';
  function selected(){
    const item=items.find(row=>row.id===select.value)??items[0];
    el('warm').hidden=!select.value;
    el('policyTools').hidden=!item;
    if(!item)return;
    save.hidden=false;
    save.download=item.name;
    save.href=endpoint+'/checkpoint?id='+item.id;
    save.textContent=select.value?'Save selected':'Save latest';
    save.title='Download '+item.label.toLowerCase()+' as '+item.name;
  }
  async function read(id){
    const list=await (await request('/checkpoints')).json();
    items=list.items;
    const previous=id??select.value;
    select.replaceChildren(new Option('From scratch',''));
    for(const row of items){
      const stamp=new Date(row.time).toLocaleString(undefined,{month:'short',day:'numeric',hour:'2-digit',minute:'2-digit',second:'2-digit'});
      select.add(new Option(row.label+' · '+stamp,row.id));
    }
    if(items.some(row=>row.id===previous))select.value=previous;
    selected();
  }
  select.onchange=selected;
  el('import').onclick=()=>upload.click();
  upload.onchange=async()=>{
    const file=upload.files?.[0];
    if(!file)return;
    try{
      el('error').textContent='';
      if(!file.name.toLowerCase().endsWith(upload.accept))throw Error('This task takes '+upload.accept+' checkpoints.');
      el('import').disabled=true;
      const response=await request('/checkpoint',{method:'POST',headers:{'X-Rumoca-Lab':'1'},body:file});
      await read((await response.json()).id);
    }catch(error){fail(error);}
    finally{upload.value='';el('import').disabled=false;}
  };
  return {
    argument(){return select.value?'&checkpoint='+encodeURIComponent(select.value):'';},
    show(state,live,running){
      el('policies').hidden=!live||running;
      if(!live||running){if(running)revision='';return;}
      const key=state.run+'/'+state.phase;
      if(key===revision||generating)return;
      revision=key;
      generating=true;
      read().catch(fail).finally(()=>{generating=false;});
    },
  };
}
