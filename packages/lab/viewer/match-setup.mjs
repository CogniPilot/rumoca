import {contacts, formation, matchModes} from './gui-f16-deck.mjs';
import widgets from './gui-actions.mjs';
import {FleetAddition,FleetCamera,FleetPlacement,FleetPlan,FleetSeat,FleetSlot} from './generated/flight.mjs';

const callsigns=[formation.firstCallsign,formation.secondCallsign];
const cameras=['follow','cockpit','duel'];

function plan(rows,armed=false){
  return FleetPlan({count:rows.length,capacity:contacts.capacity,
    groups:new Set(rows.map(row=>Number(row[0]))).size,armed:+armed});
}

// The formation is part of the shareable session URL. Validate it against
// the chosen world's traffic definition before starting any workers.
export function parseFormation(pilot, spec) {
  const {match, controllers} = pilot;
  if(!match) return [];
  const rows = spec == null ? match.seats : spec.split(',').map(row=>row.split('.'));
  if(!plan(rows).valid)throw Error(formation.outOfRange);
  const occupied=new Set();
  let blueBefore=0;
  return rows.map(([side,spawn,law,fidelity,...extra],seat)=>{
    const team=Number(side);
    const row=FleetSeat({seat,team,blueBefore,handFlown:+(law==='manual'),
      controllerKnown:+controllers.some(c=>c.value===law),spawnKnown:+match.spawn.includes(spawn),
      occupied:+occupied.has(spawn),hasOverride:+(fidelity!=null),
      wellFormed:+(!extra.length && (fidelity==null || /^[a-z][a-z0-9-]*$/.test(fidelity)))});
    if(!row.valid)throw Error(formation.unknownSeat+' '+(seat+1));
    if(row.duplicate)throw Error(formation.occupied);
    occupied.add(spawn);
    blueBefore=row.nextBlue;
    const name=callsigns[row.side]+' '+row.number;
    return {team,spawn,law,manual:Boolean(row.manual),name,...(fidelity?{fidelity}:{})};
  });
}

function placeSeats(seats,spawn,fly){
  const occupant=seats.findIndex(row=>row[1]===spawn);
  return seats.map(([team,,law,tier],seat)=>{
    const slot=FleetPlacement({seat,occupant,selected:+!!spawn,fly});
    return [team,slot.source<0?spawn:seats[slot.source][1],slot.manual?'manual':law,tier];
  });
}

function currentSeats(pilot,params){
  if(params.get('pilot')==='match'&&params.has('seats')){
    try {
      return parseFormation(pilot,params.get('seats')).map(p=>[p.team,p.spawn,p.law,p.fidelity]);
    } catch {} // The editor remains usable when opening an invalid link.
  }
  return pilot.match.seats;
}

export function moveMatch(pilot,spawn,url){
  const rows=placeSeats(currentSeats(pilot,url.searchParams),spawn,0);
  return matchLink(pilot,rows,matchArmed(url.searchParams),url);
}

export function matchLink(pilot, rows, armed, base) {
  const profiles=rows.slice(1).map(row=>row[3]);
  const seats=rows.map(([team,spawn,law],seat)=>{
    const {profile}=FleetSlot({seat,count:rows.length,overrides:profiles.length});
    const model=profiles[profile];
    return (model?[team,spawn,law,model]:[team,spawn,law]).join('.');
  }).join(',');
  const [first]=parseFormation(pilot,seats);
  const url=new URL(base);
  const params=url.searchParams;
  params.delete('controller');
  const selected=rows[0][3];
  if(selected===widgets.fidelity.initialValue) params.delete('fidelity');
  else if(selected) params.set('fidelity',selected);
  const {view}=FleetCamera({manual:+first.manual,armed:+armed,cockpit:+(params.get('camera')==='cockpit'),wide:1});
  for(const [key,value] of Object.entries({
    entity:pilot.model,spawn:first.spawn,pilot:'match',seats,
    camera:cameras[view],armed:armed?'1':'0',
  }))params.set(key,value);
  return url;
}

export function matchArmed(params) {
  return params.get('armed')!=='0';
}

export function addFormation(panel, world, pilot, signal) {
  const group=document.createElement('details');
  group.className='match-setup';
  const append=(parent,tag,text,cls='')=>{
    const node=document.createElement(tag);
    node.className=cls;
    if(text)node.textContent=text;
    parent.append(node);
    return node;
  };
  const presets=[];
  function launch(label,rows) {
    const link=append(panel,'a',label,'session-action');
    presets.push({link,rows});
  }
  const {seats,spawn}=pilot.match;
  const points=spawn.map(id=>[id,world.spawnPoints.find(p=>p.id===id)?.label??id]);
  const laws=pilot.controllers.map(c=>[c.value,c.value.toUpperCase()]);
  append(panel,'strong',formation.title,'session-title');
  const label=append(panel,'label',formation.armament,'session-choice');
  const enabled=append(label,'input');
  enabled.type='checkbox';
  const params=new URL(location.href).searchParams;
  enabled.checked=matchArmed(params);
  launch(matchModes.watch,seats);
  launch(matchModes.fly,placeSeats(seats,pilot.spawn,1));
  panel.append(group);
  append(group,'summary',formation.edit);
  const form=append(group,'form');
  const list=append(form,'div');
  function choice(row,title,items,value) {
    const select=append(row,'select');
    select.setAttribute('aria-label',title);
    for(const [k,v] of items)select.add(new Option(v,k,false,String(k)===String(value)));
    return select;
  }
  const values=()=>Array.from(list.children,row=>Array.from(row.querySelectorAll('select'),x=>x.value));
  let models=[];
  function addModel(row,model){
    if(!models.length)return;
    const selector=choice(row,widgets.fidelity.label,models,model??'');
    selector.className='match-model';
    selector.title=widgets.fidelity.label+' · '+formation.inherit;
  }
  function add([team,spawn,law,model]){
    const seat=list.children.length;
    const {lead}=FleetSlot({seat,count:seat+1,overrides:0});
    const row=append(list,'div',null,'match-pilot');
    choice(row,formation.team,[[1,formation.firstTeam],[2,formation.secondTeam]],team);
    choice(row,formation.spawn,points,spawn);
    choice(row,formation.pilot,lead?[['manual',formation.owner],...laws]:laws,law);
    if(model)row.dataset.model=model;
    addModel(row,model);
    if(!lead){
      const button=append(row,'button','×');
      button.type='button';
      button.setAttribute('aria-label',formation.remove);
      button.addEventListener('click',()=>{row.remove();refresh();},{signal});
    }
  }
  const extra=append(form,'button',formation.add);
  extra.type='button';
  const status=append(form,'small',null,'session-credit');
  const go=append(form,'button',formation.start);
  go.type='submit';
  function addition(rows){
    const point=points.find(([id])=>!rows.some(r=>r[1]===id));
    const next=FleetAddition({count:rows.length,capacity:contacts.capacity,controllers:laws.length,spare:+!!point});
    return {...next,spawn:point?.[0]};
  }
  function refresh(){
    for(const {link,rows} of presets)link.href=matchLink(pilot,rows,enabled.checked,location.href).href;
    const rows=values();
    extra.disabled=!addition(rows).enabled;
    try{
      const url=matchLink(pilot,rows,enabled.checked,location.href);
      go.disabled=false;
      status.textContent=plan(rows,enabled.checked).contested?formation.contest:formation.practice;
      return url;
    }catch(error){
      go.disabled=true;
      status.textContent=error.message;
    }
  }
  extra.addEventListener('click',()=>{
    const next=addition(values());
    if(!next.enabled)return;
    add([next.team,next.spawn,laws[next.controller][0]]);
    refresh();
  },{signal});
  enabled.addEventListener('change',refresh,{signal});
  form.addEventListener('change',refresh,{signal});
  form.addEventListener('submit',event=>{
    event.preventDefault();
    const url=refresh();
    if(url)location.assign(url);
  },{signal});
  currentSeats(pilot,params).forEach(add);
  refresh();
  return variants=>{
    models=[['',formation.automatic],...widgets.fidelity.choices.map(({value,label})=>[value,label]),...variants.map(v=>[v.id,v.label])];
    for(const row of list.children){
      if(!row.querySelector('.match-model'))addModel(row,row.dataset.model);
    }
    refresh();
  };
}
