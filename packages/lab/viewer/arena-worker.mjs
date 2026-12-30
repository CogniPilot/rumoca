// Each independent aircraft advances in its own worker. Exchange only
// committed snapshots at the 25 Hz game clock shared by all pilots.
import {createProfiledWorker} from './worker-profile.mjs';

import {readyStep,startup} from './gui-launcher.mjs';
import {bindings,flightTraining} from './gui-f16-deck.mjs';
import {matchPresentation} from './match-presentation.mjs';
import {FleetDeparture,FleetNotice,FleetPublication,FleetRate} from './generated/flight.mjs';
import {carriedSlots,fleetClock,fleetCommand,fleetDeadline,fleetFlow,fleetWriter} from './match-step.mjs';
const present=matchPresentation();
let pack, batch, schedule, timing;
let dispatched;

let pending=[];
let director,workers;
let roster, simulation, arena, version, focus=0, speed=0, timer, next;
const weapons=new Map(bindings.flatMap(b=>[b.key,b.alternate].filter(Boolean).map(k=>[k,b.action])));
const held=new Set(), tapped=new Set();
let frames=[], count=0, ready=false, advancing=false, reset=false, announced=false;

function fail(error){
  clearTimeout(timer);
  for(const seat of roster??[])seat.worker?.terminate();
  postMessage({error:error?.message??String(error)});
  close();
}

function firing(weapon){
  return tapped.has(weapon)||Array.from(held).some(code=>weapons.get(code)===weapon);
}

function instruments(values){
  if(!roster.armed)return values;
  const channels=simulation.instrument_values(focus);
  const data=new Float64Array(values.length+channels.length);
  data.set(values);
  data.set(channels,values.length);
  return data;
}

const launchNotices=[undefined,'launchEmpty','launchLow','launchWait'];

function publish(notice){
  arena=simulation.snapshot();
  const primary=frames[focus];
  const pilot=arena.pilots[focus];
  const original=roster[0].info;
  const watchSince=director.since();
  const info=announced?undefined:roster.armed?{...original,instruments:[...original.instruments,...simulation.instrument_names()]}:original;
  if(timing)timing.ms=performance.now();
  postMessage({...primary,timing,dispatchedAt:batch?.dispatchedAt,instruments:instruments(primary.instruments),info,
    notice,time:arena.elapsed,presentationTime:arena.elapsed,terminal:watchSince!=null,watchSince,
    sprites:announced||!roster.armed?undefined:simulation.sprites(),
    pilotPhase:pilot.phase,focus,arena,mounts:announced?undefined:simulation.stores(),
    fleet:frames.map((f,i)=>({poses:f.poses,swept:f.swept,carried:f.carried,
      flow:i===focus ? undefined : roster[i].flow(f.instruments),
      terrainAlert:!!roster[i].flight.terrainAlert,
      airspeed:f.instruments[roster[i].slots.airspeed],height:f.instruments[roster[i].slots.heightAboveAirport]})),
    solveMs:Math.max(...frames.map((f,i)=>roster[i].submitted ? f.solveMs : 0)),budgetMs:batch?.budgetMs ?? 0});
  announced=true;
}

function completed(){
  advancing=false;
  const initial=!ready;
  const prior=arena?.pilots[0];
  arena=simulation.tick_fleet(initial?0:batch.stepSize,pack(frames));
  for(const [i,seat] of roster.entries()){
    const {onRunway,climbed}=seat.flight;
    seat.departing=FleetDeparture({starting:+initial,onRunway,climbed,departing:seat.departing??0}).nextDeparture;
    if(initial)seat.components=arena.pilots[i].components;
  }
  const {rack,missiles}=arena.pilots[0];
  const {message}=FleetNotice({tapped:+tapped.has('missile'),previousRack:prior?.rack??rack,
    rack,missiles,low:roster[0].flight.low});
  tapped.clear();
  ready=true;
  focus=director.choose(simulation);
  const {immediate}=FleetPublication({starting:+initial,rate:speed,message,detail:+(frames[focus].detail!=null)});
  if(present(performance.now(),arena,focus,immediate,batch?.budgetMs))publish(launchNotices[message]);
}

function loading(){
  const steps=roster.reduce((sum,seat)=>sum+(seat.steps??0),0);
  const pending=roster.filter(seat=>seat.steps!==readyStep);
  const first=pending.sort((a,b)=>(a.steps??0)-(b.steps??0))[0];
  const phase=first?.loadPhase??startup.fleet;
  postMessage({phase,steps,ready:roster.length-pending.length});
}
function received(i,data){
  if(data.hardware || 'check' in data) return postMessage({...data,seat:i});
  if(data.error)return fail(data.error);
  if(data.phase){
    roster[i].steps=data.steps;
    roster[i].loadPhase=data.phase;
    return loading();
  }
  if(data.info){
    roster[i].steps=readyStep;
    roster[i].info=data.info;
    roster[i].slots=Object.fromEntries(data.info.instruments.map((k,j)=>[k,j]));
    roster[i].flow=fleetFlow(roster[i].slots);
  }
  if(ready)workers.reply(i,roster[i].start,roster[i].sent,performance.now());
  if(data.packet)pending[i]=data.packet;
  else frames[i]=data;
  if(--count>0){
    if(!announced)loading();
    return;
  }
  const commit=timing && performance.now();
  if(ready)workers.update();
  if(timing && ready){
    timing.packets++;
    timing.ticks+=batch.count;
    timing.waitMs+=commit-dispatched;
    let longest=0;
    for(const [i,pilot] of arena.pilots.entries()){
      if(!pilot.health)continue;
      const cost=data.packet ? pending[i].reduce((sum,f)=>sum+f.solveMs,0) : frames[i].solveMs;
      longest=Math.max(longest,cost);
    }
    timing.solveMs+=longest;
  }
  if(!data.packet)completed();
  else{
    for(let j=0;j<batch.count;j++){
      for(const [k,pilot] of arena.pilots.entries()){
        if(pilot.health)frames[k]=pending[k][j];
      }
      completed();
    }
    pending=[];
  }
  if(timing)timing.commitMs+=performance.now()-commit;
  plan();
}
function newMatch(){
  director?.free();
  workers?.free();
  workers=new version.WorkerSchedule(roster.length);
  batch=undefined;
  director=new version.Director();
  schedule=fleetClock(roster.every(s=>s.entry.fidelity?.id==='surrogate'));
  pack=fleetWriter(roster,firing);
  return new version.Arena(new Uint8Array(roster.map(seat=>seat.team)),roster.armed);
}

function plan(){
  clearTimeout(timer);
  if(advancing||!ready)return;
  if(reset){
    reset=false;
    ready=false;
    focus=0;
    held.clear();tapped.clear();
    next=performance.now();
    simulation.free();
    simulation=newMatch();
    count=roster.length;
    for(const seat of roster){
      seat.submitted=false;
      seat.worker.postMessage({reset:true,rejoin:true});
    }
    return;
  }
  if(!speed)return;
  const wait=next-performance.now();
  if(wait<=0 && arena.pilots.some(p=>p.health))advance();
  else timer=setTimeout(advance,Math.max(0,wait));
}
function advance(){
  if(!speed)return;
  const {rate}=FleetRate({requested:speed,showingLoss:+director.showing_loss(),decided:+(arena.winner!=null)});
  batch=schedule(rate);
  dispatched=performance.now();
  // The page and dedicated workers have different monotonic clock origins.
  batch.dispatchedAt=performance.timeOrigin+dispatched;
  next=fleetDeadline(next,dispatched,batch.periodMs,rate);
  advancing=true;
  count=0;
  for(const i of workers.dispatch()){
    const seat=roster[i],pilot=arena.pilots[i];
    seat.submitted=!!pilot.health;
    if(!seat.submitted)continue;
    seat.start=performance.now();
    count++;
    seat.worker.postMessage(fleetCommand(seat,pilot,batch));
    seat.sent=performance.now();
  }
  if(!count){completed();plan();}
}

async function open(data){
  if(data.measure)timing={packets:0,ticks:0,waitMs:0,solveMs:0,commitMs:0};
  roster=data.match;
  roster.armed=data.armed;
  if(!/^[a-f0-9]{16}$/.test(data.version))throw Error('Invalid session version');
  const base=new URL('./sessions/'+data.version+'/',import.meta.url);
  const bytes=fetch(new URL('rumoca_lab_bg.wasm',base)).then(async response=>{
    if(!response.ok)throw Error('Cannot open the session player');
    if(response.headers.get('Content-Type')==='application/wasm')return WebAssembly.compileStreaming(response);
    return WebAssembly.compile(await response.arrayBuffer());
  });
  const compiled=await bytes;
  version=await import(new URL('rumoca_lab.js',base).href);
  await version.default({module_or_path:compiled});
  simulation=newMatch();
  // Flight.carried is a separate Render system from the cannon emitters.
  const carried=roster.armed?carriedSlots:0;
  count=roster.length;
  loading();
  for(const [i,seat] of roster.entries()){
    const worker=createProfiledWorker(new URL('./placement-worker.mjs',import.meta.url),seat.name);
    seat.worker=worker;
    worker.onerror=fail;
    worker.onmessage=event=>{try{received(i,event.data);}catch(error){fail(error);}};
    worker.postMessage({entry:seat.entry,version:data.version,compiled,optimize:data.optimize,solids:data.solids,shore:data.shore,carried,
      pilot:seat.manual?null:data.pilot,law:seat.law,weights:seat.law===flightTraining.controller?data.weights:[]});
  }
}
self.onmessage=async({data})=>{
  try{
    if(data.entry)await open(data);
    else if(data.environment)for(const seat of roster)seat.worker.postMessage(data);
    else if(data.speed!=null){
      speed=data.speed;
      next=performance.now();
      plan();
    }else if(data.focus!=null && ready && arena.pilots[data.focus]?.health){
      focus=director.choose(simulation,data.focus);
      if(!advancing)publish();
    }else if(data.reset){reset=true;plan();}
    else if(roster?.[0]?.manual){
      if(roster.armed && weapons.has(data.code)){
        if(data.down){held.add(data.code);tapped.add(weapons.get(data.code));}
        else held.delete(data.code);
      }else if(data.code==='Home'&&data.down&&!held.has('ShiftLeft')&&!held.has('ShiftRight')){
        reset=true;plan();
      }else{
        if(data.blur){held.clear();tapped.clear();}
        if(data.code?.startsWith('Shift')){
          if(data.down)held.add(data.code);
          else held.delete(data.code);
        }
        roster[0].worker.postMessage(data);
      }
    }
  }catch(error){fail(error);}
};
