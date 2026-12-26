// A host adapter offers a live session. The same catalog also describes
// placements with no live system (including entities without a plant).
import {noEntity,worlds} from './worlds.mjs';
import {adapterFor,missingServices} from './scenario.mjs';

export function suggested(entity,point) {
  const has=tag=>entity.tags?.includes(tag);
  return (point?.suggest??[]).some(({any=[],all=[],none=[]})=>
    (any.length + all.length + none.length > 0) && (!any.length||any.some(has)) && all.every(has) && !none.some(has));
}

export function worldId(entry) {
  return Object.keys(worlds).find(id=>[worlds[id].model,worlds[id].previousModel].includes(entry.model))
    ?? entry.key.replace(/([a-z])([A-Z])/g,'$1-$2').toLowerCase();
}

export function placementCatalog(entries,live,availableAdapters = new Set()) {
  const entities=entries.filter(item=>item.kind==='Entities'&&item.key);
  const available=new Map(live.map(item=>[item.id,item]));
  for(const entry of entries.filter(item=>item.kind==='Worlds'&&item.key)){
    const id=worldId(entry);
    const option=available.get(id)??{id,name:entry.name,model:entry.model,bindings:new Map(),labels:new Map()};
    const connected=worlds[id]?.entities??{};
    const choices=new Map();
    for(const [key,label] of option.labels){
      const entity=entities.find(item=>item.key===connected[key]);
      choices.set(key,{label,entity,live:true});
    }
    for (const key of worlds[id]?.previewOnly ?? []) {
      if (!availableAdapters.has(key)) continue;
      const entity = entities.find(item => item.key === connected[key]);
      if (entity) choices.set(key, {label:entity.name, entity, live:true, solo:true});
    }
    for(const entity of entities){
      if([...choices.values()].some(item=>item.entity===entity))continue;
      const key=entity.key==='Actor'?'actor':entity.key;
      choices.set(key,{label:entity.name,entity,live:false, missing:missingServices(entry,entity)});
      const adapter=adapterFor(entry,entity);
      if(adapter)option.bindings.set(key,adapter);
    }
    if(!choices.has(noEntity))choices.set(noEntity,{label:'None',live:false});
    available.set(id,{...option,environment:entry.environment,entry,choices,points:entry.spawnPoints??[]});
  }
  return [...available.values()];
}

export function placementAddress(here,world,entity,spawn){
  const url=new URL('./',here);
  url.searchParams.set('placement',world.id);
  if(entity)url.searchParams.set('entity',entity.id);
  if(spawn)url.searchParams.set('spawn',spawn);
  return url;
}

export function placementSelection(catalog,params){
  const world=catalog.find(m=>m.id===params.get('placement')&&m.kind==='Worlds');
  const entity=catalog.find(m=>m.id===params.get('entity')&&m.kind==='Entities');
  const point=world?.spawnPoints?.find(p=>p.id===params.get('spawn'))??world?.spawnPoints?.[0];
  if(!world||!point||(!entity&&params.has('entity')))throw Error('Unknown catalog placement.');
  return {world,entity,point};
}

export const catalogSites = new WeakMap();
