import {sceneKit as T} from './frames.mjs';
import {labRuntime} from './modelica-gltf.mjs';
import {matchPlayback} from './match-presentation.mjs';
import {remoteDetail} from './match-detail.mjs';
import {addSpawnedModel} from './model-spawn.mjs';
import {bindings,formation,notices} from './gui-f16-deck.mjs';
import {MatchDamage,MatchNotice,MatchStatus} from './generated/flight.mjs';
export {matchArmed} from './match-setup.mjs';
import {parseFormation} from './match-setup.mjs';
import {matchAudio} from './match-audio.mjs';
import {helmetLayer} from './match-helmet.mjs';
import {sessionAt} from './session-index.mjs';
import {mountFleetEffects} from './worlds/city/flight-effects.mjs';

const labels=Object.fromEntries(bindings.map(({action,label})=>[action,label]));
const statuses=['',formation.inbound,labels.chaff,labels.flare,formation.out];
const observers=['',formation.following,formation.lost];
const results=[formation.draw,formation.firstWin,formation.secondWin];

export function matchControls(info){
  const reserved=new Set(bindings.filter(b=>b.alternate).map(b=>b.alternate.replace(/^Pad/,'')));
  for(const row of info.shortcuts){
    for(const chord of row.buttons)if(reserved.has(chord.pad))chord.pad='';
  }
  const shortcuts=bindings.map(({label,key,alternate})=>{
    info.keys.push(key);
    if(alternate)info.keys.push(alternate);
    const legend=key==='Comma'?',':key==='Period'?'.':key.replace(/^Key/,'');
    return {label,buttons:[{label:legend,keys:[key],pad:alternate.replace(/^Pad/,'')}]};
  });
  info.shortcuts.unshift(...shortcuts);
}

export function matchSeats({world,entity},index,fidelity,circuit) {
  const query=new URL(location.href).searchParams;
  return parseFormation(circuit,query.get('seats')).map(seat=>{
    const point=world.spawnPoints.find(p=>p.id===seat.spawn);
    const model=seat.fidelity??fidelity??'full';
    const entry=point&&sessionAt(index,world,entity,point,model);
    if(!entry)throw Error('Missing '+model+' session for '+seat.spawn);
    return {...seat,entry};
  });
}

function element(root,tag,css,label='') {
  const node=document.createElement(tag);
  node.className=css;
  node.textContent=label;
  root.append(node);
  return node;
}

function projection(canvas,api,signal,entries){
  const screen=new T.Matrix4();
  const markers=new api.FlightMarkers();
  signal.addEventListener('abort',()=>markers.free(),{once:true});
  return (camera,cockpit,armed,{arena,focus,fleet})=>{
    camera.updateMatrixWorld();
    screen.multiplyMatrices(camera.projectionMatrix,camera.matrixWorldInverse);
    const viewer=arena.pilots[focus];
    const show=markers.begin(screen.elements,canvas.clientWidth,canvas.clientHeight,
      [focus,viewer.team,viewer.target??NaN,viewer.lock,viewer.missiles,viewer.health,arena.winner!=null],cockpit,armed);
    for(const [i,p] of arena.pilots.entries()){
      const label=entries[i].label;
      const pos=markers.track(i,p.team,p.health,viewer.contacts?.[i]?.distance,fleet[i].poses.subarray(0,3));
      label.hidden=!pos;
      if(pos)label.style.transform='translate('+pos[0]+'px,'+pos[1]+'px) translate(-50%,-50%)';
    }
    return show?markers:null;
  };
}

function matchRoster(root,panel,seats,worker,signal,api){
  const roster=element(panel,'div','match-roster');
  const toolbar=element(roster,'div','match-toolbar');
  const telemetry=element(toolbar,'output','match-status');
  const toggle=element(toolbar,'button','session-action',formation.names);
  toggle.title=formation.namesHint;
  toggle.setAttribute('aria-label',formation.namesLabel);
  const list=element(roster,'div','match-list');
  signal.addEventListener('abort',()=>roster.remove(),{once:true});
  const preference=(key,value)=>{
    try{
      const id='rumoca.match.'+key;
      if(value!=null)localStorage.setItem(id,String(value));
      return localStorage.getItem(id)!=='false';
    }catch{return true;}
  };
  const entries=seats.map(({name,law,team},i)=>{
    const card=element(list,'button','session-action match-seat team-'+team);
    const title=element(card,'strong','',name);
    const text=element(card,'span','');
    const health=element(card,'b','');
    const label=element(root,'button','match-label team-'+team);
    element(label,'strong','',name);
    const distance=element(label,'span','');
    card.title=formation.follow+' '+name+' ('+(i+1)+')';
    label.hidden=true;
    label.title=card.title;
    for(const node of [card,label]){
      node.style.setProperty('--team',formation.tracks.colors[team]);
      node.addEventListener('click',()=>worker.postMessage({focus:i}),{signal});
    }
    return {card,title,text,health,label,distance};
  });
  const names=on=>{
    root.classList.toggle('no-names',!on);
    toggle.setAttribute('aria-pressed',String(on));
  };
  names(preference('names'));
  toggle.addEventListener('click',()=>{
    const value=root.classList.contains('no-names');
    preference('names',value);
    names(value);
  },{signal});
  addEventListener('keydown',event=>{
    if(event.repeat||event.altKey||event.metaKey||event.ctrlKey||event.target?.matches?.('select,input,textarea'))return;
    if(event.code===formation.namesKey&&!document.querySelector('dialog[open]'))toggle.click();
    const seat=Number(event.key)-1;
    if(entries[seat])entries[seat].card.click();
  },{signal,capture:true});
  const info=element(root,'div','match-result');
  info.hidden=true;
  const watching=element(root,'output','match-watching');
  watching.hidden=true;
  const message=element(info,'strong','');
  const rematch=element(info,'button','match-option',formation.rematch);
  rematch.addEventListener('click',()=>{
    rematch.disabled=true;
    message.textContent=formation.resetting;
    worker.postMessage({reset:true});
  },{signal});
  return {entries,update(state,focus){
    let view;
    state.pilots.forEach((p,i)=>{
      const item=entries[i],d=p.defense;
      const card=MatchStatus({seat:i,focus,health:p.health,hit:p.hit??0,burning:d?.burning??0,
        masked:d?.masked??0,incoming:+!!d?.incoming,winner:state.winner??-1,tone:p.tone??0});
      if(card.current)view=card;
      item.card.disabled=!card.active;
      item.card.setAttribute('aria-current',String(!!card.current));
      item.card.classList.toggle('hit',!!card.highlight);
      item.text.textContent=seats[i].law.toUpperCase()+' · '+(card.active?p.health+'% · ':'')+(statuses[card.status]||p.phase);
      const distance=api.contactDistance(state.pilots[focus].contacts?.[i]?.distance);
      if(item.distance.textContent!==distance)item.distance.textContent=distance;
      item.health.style.width=p.health+'%';
    });
    const p=state.pilots[focus];
    const damage=p.components?.flatMap((v,i)=>MatchDamage({health:v}).show?[formation.parts[i]+' '+v+'%']:[]).join(' · ');
    telemetry.textContent=api.matchClock(state.elapsed)+'  '+seats[focus].name+(damage?'\n'+damage:'');
    watching.hidden=!view.observer;
    const subject=observers[view.observer]+' '+seats[focus].name;
    if(watching.textContent!==subject)watching.textContent=subject;
    info.hidden=view.result<0;
    if(info.hidden)rematch.disabled=false;
    else message.textContent=results[view.result];
    return view;
  }};
}

export async function mountMatch(placement,canvas,seats,worker,signal,frameBinding,players,surface) {
  const api=T.native ?? await labRuntime();
  if(signal.aborted)return;
  const playback=matchPlayback(api,signal);
  const root=element(canvas.parentElement,'div','air-match');
  const hud=matchRoster(root,players,seats,worker,signal,api);
  const project=projection(canvas,api,signal,hud.entries);
  const helmet=placement.equipment && helmetLayer(root,api,signal);
  const notice=element(root,'output','match-watching');
  notice.hidden=true;
  let openedMs=-1;
  function showNotice(id){
    notice.textContent=notices[id];
    openedMs=performance.now();
    notice.hidden=false;
  }
  const models=seats.slice(1).map(({entry})=>{
    const body=placement.body.clone();
    body.visible=false;
    addSpawnedModel(placement.body.parent,body);
    const effects=mountFleetEffects(body,signal,placement.entity.id);
    return {body,effects,...frameBinding({body,entity:placement.entity},entry,signal)};
  });
  const detail=remoteDetail(models.map(model=>model.body),api);
  const bodies=[];
  placement.chartTracks={style:formation.tracks,roster:seats,bodies};
  let latest,visuals,mounts,sprites;
  if(placement.equipment){
    placement.matchAudio=matchAudio(placement,seats);
    import('./match-visuals.mjs').then(({matchVisuals})=>matchVisuals(placement,seats.length,signal,surface))
      .then(show=>{
        visuals=show;
        if(latest)visuals?.update({...latest,mounts,sprites,bodies});
      }).catch(error=>{if(!signal.aborted)console.warn('Match assets',error);});
  }
  function commit(data){
    const {arena,focus}=data;
    if(data.info)playback.bind(data.info.instruments);
    if(!latest && seats[0].manual)showNotice(helmet?'armOn':'armOff');
    if(data.notice)showNotice(data.notice);
    if(data.mounts)mounts=data.mounts;
    if(data.sprites)sprites=data.sprites;
    placement.matchAudio?.update(data);
    const status=hud.update(arena,focus);
    canvas.dataset.match=status.result<0?'playing':String(status.result);
    canvas.dataset.follow=seats[focus].name;
    canvas.dataset.health=arena.pilots.map(p=>p.health).join(',');
    canvas.dataset.cue=String(status.cue);
    canvas.dataset.chaff=arena.pilots.map(p=>p.defense.chaff).join(',');
    canvas.dataset.flares=arena.pilots.map(p=>p.defense.flares).join(',');
    canvas.dataset.rounds=arena.pilots.map(p=>p.rounds).join(',');
    canvas.dataset.missiles=arena.pilots.map(p=>p.missiles).join(',');
  }
  function pose(data){
    const {arena,focus,fleet}=data;
    latest=data;
    let spare=0;
    for(const [i,p] of arena.pilots.entries()){
      const model=i===focus?placement:models[spare++];
      bodies[i]=model.body;
      model.body.visible=p.health>0;
      if(i===focus)continue;
      model.flow=fleet[i].flow;
      model.pose(fleet[i].poses);
      model.exposure(fleet[i].swept);
    }
    visuals?.update({...data,bodies});
  }
  const frameBoth=duelCamera(api);
  placement.matchView=(camera,view,angles)=>{
    placement.matchAudio?.view(view);
    if(view==='duel'&&latest)frameBoth(camera,latest,angles);
    if(!latest)return;
    for(const model of models)if(model.body.visible)model.effects(camera,latest.presentationTime,model.flow);
    visuals?.camera(camera,view);
    const markers=project(camera,view==='cockpit',!!placement.equipment,latest);
    notice.hidden=!MatchNotice({focus:latest.focus,winner:latest.arena.winner??-1,
      nowMs:performance.now(),openedMs,duration:formation.noticeTime}).visible;
    helmet?.(markers,canvas.clientWidth,canvas.clientHeight,camera,angles,
      placement.visor?.(),placement.displayPass?.());
    return detail(camera,canvas.height);
  };
  signal.addEventListener('abort',()=>{
    delete placement.chartTracks;
    delete placement.matchView;
    delete placement.matchAudio;
    delete placement.equipment;
    for(const model of models)model.body.removeFromParent();
    root.remove();
  },{once:true});
  return {commit,pose,prepare:playback.prepare};
}

// Frame the selected aircraft near one third of the image with the other
// pilot beyond it. Limit the slew rate through the close pass.
function duelCamera(api){
  let last,previous;
  const row=new Float64Array(17);
  return (camera,{focus,arena,fleet},{yaw=0,lift=0}={})=>{
    const target=arena.pilots[focus].target;
    if(target==null || !arena.pilots[target].health){last=undefined;return;}
    const a=fleet[focus].poses,b=fleet[target].poses,eye=camera.position;
    row.set([a[0],a[1],a[2],b[0],b[1],b[2],eye.x,eye.y,eye.z]);
    row.set([arena.elapsed,previous===focus?(last??-1):-1,camera.aspect,yaw,lift],12);
    const pose=api.duelCamera(row);
    if(!pose.length)return;
    previous=focus;
    last=arena.elapsed;
    row.set(pose.subarray(0,3),9);
    camera.up.set(0,1,0);
    camera.position.set(pose[3],pose[4],pose[5]);
    camera.lookAt(pose[6],pose[7],pose[8]);
    camera.updateMatrixWorld(true);
  };
}
