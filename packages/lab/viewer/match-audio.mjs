import {sceneKit as T,enuToScene,linkToScene} from './frames.mjs';
import {radioBanks,SoundBurst,SoundEvent,SoundFrame,SoundShot} from './generated/flight.mjs';
import {teamRadio} from './match-radio.mjs';
import {modelAssetUrl} from './worlds.mjs';

// A persistent emitter per source keeps the origin and trigger of an event
// independent of the camera's current focus.
export function matchAudio({entity,equipment},seats) {
  const count=seats.length;
  const component=equipment.matchRadio;
  if(component!==undefined && (typeof component!=='string' || !Object.hasOwn(radioBanks,component)))
    throw Error('Unknown match radio component');
  const team=component && teamRadio(radioBanks[component],seats,file=>modelAssetUrl(entity.id,file));
  const emitters=[],confirmations=new Map();
  let enabled=()=>true;
  const voices=Array.from({length:count},()=>new Map());
  const cues=new Map();
  let cockpit=false;
  for(const {clip,volume,events=[],listener,cue,...settings} of equipment.matchAudio??[]){
    const spatial=!listener && !cue;
    const url=modelAssetUrl(entity.id,clip);
    for(const voice of voices){
      const sample={trigger:0,volume:cue?0:volume};
      const emitter={transform:new T.Object3D(),settings:{...settings,spatial,propagate:spatial,
        preload:true,mode:cue?'loop':'once',clip:url},sample:()=>sample};
      emitters.push(emitter);
      if(listener && settings.speech){
        emitter.sample=()=>({...sample,volume:enabled()?volume:0});
        for(const name of events)confirmations.set(name,sample);
        break;
      }
      if(cue){
        cues.set(cue,{sample,volume});
        break;
      }
      for(const name of events)voice.set(name,emitter);
    }
  }
  emitters.push(...team?.emitters??[]);
  let elapsed=-1,wasFinished=0,eventId=0,shotId=0;
  const firing=new Float64Array(count).fill(-1);
  function trigger(index,name,position){
    const emitter=voices[index]?.get(name);
    if(!emitter)return;
    if(position)enuToScene(...position,emitter.transform.position);
    emitter.sample().trigger++;
  }
  return {emitters,voiceEnabled(read){enabled=read;},configure:team?.configure,tune:team?.tune,get teamChannel(){return team?.tuned;},view(mode){cockpit=mode==='cockpit';},update({arena,fleet,focus}){
    const current=arena.pilots[focus],finished=+(arena.winner!=null);
    const {restart,audibleTone}=SoundFrame({elapsed:arena.elapsed,previousElapsed:elapsed,
      finished,wasFinished,health:current?.health??0,tone:current?.tone??0});
    team?.update({arena,focus,fleet,restart});
    for(const [id,{sample,volume}] of cues)sample.volume=audibleTone===id?volume:0;
    if(restart){
      shotId=eventId=0;
      firing.fill(-1);
    }
    elapsed=arena.elapsed;
    wasFinished=finished;
    for(const [i,pilot] of arena.pilots.entries()){
      const gun=voices[i].get('cannon');
      if(!gun)continue;
      linkToScene(fleet[i].poses,0,gun.transform);
      const burst=SoundBurst({elapsed,lastStart:firing[i],spacing:gun.settings.repeat,flash:pilot.flash??0});
      firing[i]=burst.nextStart;
      if(burst.fire)trigger(i,'cannon');
    }
    let newest=shotId;
    for(const shot of arena.shots){
      const {launch,interior}=SoundShot({id:shot.id,seen:shotId,missile:+!!shot.missile,
        owner:shot.owner,focus,cockpit:+cockpit,hasInterior:+voices[focus].has('cabinLaunch')});
      if(launch)trigger(shot.owner,interior?'cabinLaunch':'launch',shot.origin??shot.position);
      newest=Math.max(newest,shot.id);
    }
    shotId=newest;
    for(const event of arena.events){
      const {fresh,confirmation,interior}=SoundEvent({id:event.id,seen:eventId,plane:event.plane,focus,
        cockpit:+cockpit,manual:+!!seats[focus]?.manual,speech:+enabled(),burst:+(event.kind==='burst'),
        damaged:+(event.part!=null),hasInterior:+voices[focus].has('cabinHit')});
      if(!fresh)continue;
      eventId=event.id;
      const voice=confirmations.get(event.kind);
      if(confirmation && voice)voice.trigger++;
      trigger(event.plane,interior?'cabinHit':event.kind,event.position);
    }
  }};
}
