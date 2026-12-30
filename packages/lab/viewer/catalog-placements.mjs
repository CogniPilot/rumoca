// A host adapter offers a live session. The same catalog also describes
// placements with no live system (including entities without a plant).
import {discoverable, placementText, catalogLinks, characterTag, TagRule, CameraAccess, CameraMenu,
  HostChoice, CatalogLink, PilotLink, PilotLaunch, PilotAccess} from './gui-launcher.mjs';
import worlds from './world-hosts.json' with {type:'json'};
import {installedCatalog} from './catalog-worlds.mjs';
import {hostKey,placementWorld,variant,noEntity} from './scenario.mjs';

const entityKeys = new Map(catalogLinks.entityKeys);

export function suggested(entity,point) {
  const hits=tags=>tags.filter(tag=>entity.tags?.includes(tag)).length;
  return (point?.suggest??[]).some(({any=[],all=[],none=[]})=>TagRule({
    anyCount:any.length, allCount:all.length, noneCount:none.length,
    anyHits:hits(any), allHits:hits(all), noneHits:hits(none),
  }).suggested);
}

export const isCharacter = entity => !!entity?.tags?.includes(characterTag);

export function cameraAccess(entity, view) {
  return CameraAccess({hasEntity:+!!entity, character:+isCharacter(entity),
    firstPerson:+(view?.mode==='firstPerson'), rootFrame:+(view?.frame==='root'),
    rootAnchor:+(view?.anchor==='root'), worldAnchor:+(view?.anchor==='world')});
}

export function cameraMenu(entity,world,duel,presets) {
  const seats=entity?.cameras?.filter(view=>cameraAccess(entity,view).seat)??[];
  const observers=world.cameras?.filter(view=>cameraAccess(entity,view).observer)??[];
  const at=slot=>CameraMenu({seats:seats.length,observers:observers.length,formation:+duel,slot});
  return Array.from({length:at(0).count},(_,slot)=>{
    const view=at(slot);
    if(view.onboard)return {...(seats[view.seatIndex]??presets.onboard),onboard:true};
    if(view.overview)return presets.overview;
    if(view.sharedView)return presets.shared;
    return observers[view.observerIndex]??presets.follow;
  });
}

export function pilotFor(world, entity, request='match', spawn) {
  return entity && world?.traffic?.find(p=>PilotLink({formation:+(request==='match'),
    sameEntity:+(p.entity===entity.key),hasRoster:+!!p.match,
    requested:+(p.id===request),atSpawn:+(p.spawn===spawn)}).attached);
}

export const formationFor = (world,entity) => pilotFor(world,entity)?.match;

export function pilotLaunch(pilot,requested,views=[]){
  const choices=pilot?.controllers??[];
  const {controller}=PilotLaunch({controllers:choices.length,requested:choices.findIndex(c=>c.value===requested)});
  const links=[];
  for(const {label,observer,camera} of views){
    const {offered,automated}=PilotAccess({observer:+observer,hasObserver:+!!pilot?.observer,fixedCamera:+!!camera});
    if(offered)links.push({label,camera:observer?pilot.observer:camera,automated:!!automated});
  }
  return {law:choices[controller]?.value,links};
}

export function worldId(entry) {
  return hostKey(entry.model)
    ?? entry.key.replace(/([a-z])([A-Z])/g,'$1-$2').toLowerCase();
}

export function placementCatalog(entries,live,availableAdapters = new Set(),catalogOnly = false) {
  const entities=entries.filter(item=>item.kind==='Entities'&&item.key&&discoverable(item));
  const available=new Map(live.map(item=>[item.id,item]));
  for(const entry of entries.filter(item=>item.kind==='Worlds'&&item.key)){
    const id=worldId(entry);
    const option=available.get(id)??{id,name:entry.name,model:entry.model,bindings:new Map(),labels:new Map()};
    const connected=worlds[id]?.entities??{};
    const choices=new Map();
    const offer=(key,label,previewOnly)=>{
      const entity=entities.find(item=>item.key===connected[key]);
      const {offered,live,solo}=HostChoice({mapped:+!!connected[key],hasEntity:+!!entity,
        previewOnly,adapterInstalled:+availableAdapters.has(key),catalogOnly:+catalogOnly});
      if (!offered) { option.bindings.delete(key); return; }
      choices.set(key,{label:label??entity.name,entity,live:!!live,...(solo?{solo:true}:{})});
    };
    for (const [key,label] of option.labels) offer(key,label,0);
    for (const key of worlds[id]?.previewOnly ?? []) offer(key,undefined,1);
    for(const entity of entities){
      if([...choices.values()].some(item=>item.entity===entity))continue;
      const key=entityKeys.get(entity.key)??entity.key;
      const {missing,model}=variant(entry,entity);
      choices.set(key,{label:entity.name,entity,live:false,missing});
      if(model)option.bindings.set(key,model);
    }
    if(!choices.has(noEntity))choices.set(noEntity,{label:placementText.none,live:false});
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
  const world=placementWorld(installedCatalog(catalog),params.get('placement'));
  const requested=params.get('entity');
  const visible=catalog.filter(m=>m.kind==='Entities'&&discoverable(m));
  const exact=catalog.find(m=>m.id===requested);
  const aliases=exact || !requested ? [] : visible.filter(m=>{
    const prefix=m.kind+'.'+m.key+'.';
    return requested===prefix+catalogLinks.formerEntityRoot && m.id.startsWith(prefix);
  });
  const point=world?.spawnPoints?.find(p=>p.id===params.get('spawn'))??world?.spawnPoints?.[0];
  const link=CatalogLink({hasWorld:+!!world,hasPoint:+!!point,requested:+params.has('entity'),
    exact:+!!exact,visible:+visible.includes(exact),aliases:aliases.length});
  if(!link.valid)throw Error(placementText.unknown);
  return {world,entity:link.useAlias ? aliases[0] : exact,point};
}

export const catalogSites = new WeakMap();
