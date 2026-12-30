import {checkoutCatalog,githubCatalog,readModelSources} from './fleet-repository-catalog.mjs';

export function bindRepositoryMenu(fleet,signal,spawnPosition){
  const el=id=>document.getElementById(id);
  const panel=el('repositoryModels'),models=el('repositoryModel'),instances=el('repositoryInstances'),message=el('repositoryStatus');
  let catalog,request,spawning=false,instanceKey;
  const source=el('repositoryUrl'),folder=el('repositoryFolder'),spawn=el('repositorySpawn'),remove=el('repositoryRemove');
  function update(){
    panel.hidden=!fleet.canHost();
    if(!panel.open||panel.hidden)return;
    const list=fleet.instances,key=list.map(row=>row[0]).join(',');
    if(key!==instanceKey){
      const previous=instances.value;
      instances.replaceChildren(...list.map(([id,name])=>new Option(name,id)));
      if(list.some(([id])=>id===previous))instances.value=previous;
      instanceKey=key;
    }
    remove.disabled=!instances.value;
    spawn.disabled=!catalog||spawning||list.length>=3;
  }
  async function load(local){
    request?.abort();
    const current=request=new AbortController();
    catalog=undefined;models.replaceChildren();update();message.value='Reading model catalog…';
    try{
      const next=local?await checkoutCatalog(local):await githubCatalog(source.value,current.signal);
      if(current.signal.aborted)return;
      catalog=next;
      models.replaceChildren(...next.models.map((model,i)=>new Option(model.name,String(i))));
      message.value='Loaded '+next.label;
    }catch(e){if(!current.signal.aborted)message.value=e.message;}
    finally{if(!signal.aborted)update();}
  }
  el('repositoryLoad').onclick=()=>load();
  folder.onchange=()=>{if(folder.files.length)void load(folder.files);};
  spawn.onclick=async()=>{
    const generation=fleet.generation;
    if(!catalog||!fleet.canHost()||spawning)return;
    spawning=true;update();
    const model=catalog.models[Number(models.value)];
    message.value='Loading Rumoca and compiling '+model.name+'…';
    try{
      const sources=await readModelSources(catalog,model,signal);
      if(generation!==fleet.generation||signal.aborted)return;
      const id=await fleet.spawn(model,sources,spawnPosition(),e=>{if(!signal.aborted)message.value=e.message;});
      if(!signal.aborted){update();instances.value=id;message.value=model.name+' is running.';}
    }catch(e){if(!signal.aborted)message.value=e.message;}
    finally{spawning=false;if(!signal.aborted)update();}
  };
  remove.onclick=()=>{fleet.despawn(instances.value);message.value='Model removed.';update();};
  panel.ontoggle=update;
  signal.addEventListener('abort',()=>request?.abort(),{once:true});
  update();
  return update;
}
