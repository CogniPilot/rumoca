import {loadInstance} from './fmi3/instance.mjs';
import {duckPitchAudio} from './microduck-choir-audio.mjs';
import {duckSlots} from './microduck-chorale.mjs';

const names=['C','D♭','D','E♭','E','F','F♯','G','A♭','A','B♭','B'];
function lazy(open,signal){
  let value,pending,retry=0;
  signal.addEventListener('abort',()=>value?.close?.(),{once:true});
  return ()=>{
    if(!value&&!pending&&performance.now()>=retry){
      pending=open().then(v=>{if(signal.aborted)v?.close?.();else value=v;})
        .catch(e=>{retry=performance.now()+10000;console.warn(e);}).finally(()=>{pending=undefined;});
    }
    return value;
  };
}
export function duckListening(T,output,signal,room){
  const ears=lazy(()=>loadInstance('MicroduckPerception',{}),signal);
  const song=lazy(()=>loadInstance('MicroduckSingalong',{}),signal);
  const scanFactory=lazy(()=>import('./microduck-tof.mjs').then(m=>m.headRangefinder),signal);
  const readings=new Map(),voices=new Map(),ownNotes=new Map(),choir=duckPitchAudio(output,signal);
  let last=-Infinity,scanner,scannedDuck;
  const remoteAudio=new Set(),peerPosition=new T.Vector3();
  signal.addEventListener('abort',()=>room.singNotes([]),{once:true});
  const text=(id,value)=>{const element=document.getElementById(id);if(element.textContent!==value)element.textContent=value;};
  return {voices,update({time,ducks,controlled,self,mode,camera,scene,music,cabin,open,playing}){
    for(const [id,duck] of ownNotes)if(!playing||mode!=='music'||!ducks.has(id)){
      choir.stop(self+'/'+duckSlots.indexOf(id));duck.setMusicMouth(0);ownNotes.delete(id);
    }
    if(!playing||!ducks.size)room.singNotes([]);
    if(!playing||!room.peerNotes.size){
      for(const key of remoteAudio)choir.stop(key);
      remoteAudio.clear();
    }
    if(!playing||!ducks.size&&!room.peerNotes.size)return;
    const mic=ducks.size?ears():undefined;
    if(open&&controlled&&mic){
      const factory=scanFactory();
      if(factory){
        if(scannedDuck!==controlled){scanner=factory(T,mic);scannedDuck=controlled;}
        const frame=scanner(scene,controlled.tofMount,controlled.clock());
        if(frame){
          controlled.acceptTof(frame);
          const valid=frame.distance_mm.filter((_,i)=>frame.status[i]===5);
          const grid=Array.from({length:8},(_,r)=>frame.distance_mm.slice(r*8,r*8+8)
            .map((v,i)=>frame.status[r*8+i]===5?(v/1000).toFixed(2):'   —').join(' ')).join('\n');
          text('duckDepth',grid);text('duckRanges',valid.length+'/64 returns'+(valid.length?' · nearest '+(Math.min(...valid)/1000).toFixed(2)+' m':''));
        }
      }
    }
    if(time-last<.032)return;
    const elapsed=Math.min(.16,time-last);last=time;
    const active=new Set();
    for(const [peer,packet] of room.peerNotes){
      if(performance.now()-packet.at>800){room.peerNotes.delete(peer);continue;}
      for(const note of packet.rows){
        const id=peer+'/'+note.slot;
        peerPosition.fromArray(note.position);
        const rms=choir.play(id,note,peerPosition,camera)??note.level*.25;
        voices.set(id,{id,position:{x:peerPosition.x,y:peerPosition.y,z:peerPosition.z},rms});
        active.add(id);
      }
    }
    for(const id of remoteAudio)if(!active.has(id))choir.stop(id);
    remoteAudio.clear();for(const id of active)remoteAudio.add(id);
    if(!mic)return;
    const present=new Set(ducks.values());
    for(const duck of readings.keys())if(!present.has(duck))readings.delete(duck);
    const notesToSend=[];
    const radio=music(),speaker=cabin?.(),analysis=mode==='music'?song():undefined;
    const previousNotes=[...ownNotes.keys()].map(id=>({id:self+'/'+duckSlots.indexOf(id),...readings.get(ducks.get(id))?.emission}));
    for(const [id,duck] of ducks){
      const key=self+'/'+duckSlots.indexOf(id),p=duck.subject.position;
      let s=readings.get(duck);
      if(!s){s={prior:[.003,0,0,0,0],history:new Float64Array(12)};readings.set(duck,s);}
      const cabinGain=speaker?.position?.distanceTo(p)??Infinity;
      const gain=.6*Math.min(1,(cabinGain/1.2)**-1.6);
      const cabinRms=(speaker?.rms??0)*gain;
      let voicePower=0;
      for(const voice of [...voices.values(),...previousNotes]){
        if(voice.id===key||!voice.position||!voice.rms)continue;
        const d=Math.hypot(p.x-voice.position.x,p.y-voice.position.y,p.z-voice.position.z);
        voicePower+=(voice.rms/(1+(d/3)**2))**2;
      }
      const musicRms=Math.hypot(radio?.rms??0,cabinRms);
      mic.set('prior',s.prior);mic.set('rms',Math.hypot(musicRms,Math.sqrt(voicePower)));
      [s.prior,s.event]=mic.getMany(['next','eventCode']);
      const track=musicRms>.001?(cabinRms>(radio?.rms??0)?speaker:radio):undefined;
      if(track&&s.track!==track.source){s.history.fill(0);s.track=track.source;}
      let sounding=false;
      let label=mode==='music'?'Listening for music':'Select Singalong to estimate key',amplitude=0;
      if(analysis&&track){
        analysis.set('pitchEnergy',track.bands);analysis.set('elapsed',elapsed);analysis.set('rms',musicRms);analysis.set('history',s.history);
        const [chroma,tonic,minor,correlation,notes,level]=analysis.getMany(['chroma','tonic','minor','correlation','voicing','level']);
        s.history=chroma;
        if(level>0){
          const midi=notes[duckSlots.indexOf(id)],open=Math.min(.85,level*2+.12);
          label=names[tonic]+(minor?' minor':' major')+' · '+Math.round(correlation*100)+'% profile match';
          sounding=true;notesToSend.push({slot:duckSlots.indexOf(id),midi,level,open,position:p.toArray()});
          amplitude=choir.play(key,{midi,level,open},p,camera)??level*.25;
          duck.setMusicMouth(open);ownNotes.set(id,duck);
        }
      }
      if(!sounding&&ownNotes.has(id)){choir.stop(key);ownNotes.delete(id);duck.setMusicMouth(0);}
      s.emission={rms:amplitude,position:p};
      if(s.event){duck.hearEvent();s.lastEvent={label:s.event===2?'Voice':'Noise',until:time+1.4};}
      if(duck===controlled&&open){
        const sources=[musicRms>.001?'Music':'',voicePower>1e-6?'Nearby MicroDuck':''].filter(Boolean);
        if(s.lastEvent?.until>time)sources.push(s.lastEvent.label+' detected');
        text('duckHearing',sources.join(' + ')||'Quiet');text('duckKey',label);
      }
    }
    room.singNotes(notesToSend);
  }};
}
