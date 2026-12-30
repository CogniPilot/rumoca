import {liveSpeech} from './live-speech.mjs';
import {formation, radio} from './gui-f16-deck.mjs';
import {FlightReport,RadioAdmission,RadioClip,RadioContact,RadioReply,RadioValidity,RadioRoster,
  RadioListener,RadioCycle,RadioRequest,RadioDraw,RadioPick,VoicePreview,SoundFrame,SoundShot} from './generated/flight.mjs';

function roster(seats,capacity,lead){
  const blue=seats.filter(s=>s.team===1).length, home=seats[lead]?.team;
  let blueBefore=0;
  return seats.map(({team},seat)=>{
    const role=RadioRoster({seat,team,total:seats.length,capacity,blue,blueBefore,home,lead});
    if(!role.valid)throw Error('Not enough voices for the formation');
    blueBefore=role.nextBlue;
    return role;
  });
}

export function voiceAssignments(seats,capacity){
  return roster(seats,capacity,0).map(({index,named})=>({index,named:Boolean(named)}));
}

function contact(p){
  return RadioContact({lock:p.lock,missiles:p.missiles,flash:p.flash??0});
}

function report(p,before,terrain,previousTerrain){
  const current=contact(p),prior=contact(before);
  return FlightReport({
    health:p.health, previousHealth:before.health, engine:p.components[5],
    threat:+!!p.defense.incoming, previousThreat:+!!before.defense.incoming,
    departing:+(p.phase==='Departing'), previousDeparting:+(before.phase==='Departing'),
    trackingTarget:current.tracking, previousTracking:prior.tracking,
    firing:current.firing, previousFiring:prior.firing,
    hasTarget:+(p.target!=null), previousTarget:+(before.target!=null),
    terrain:+!!terrain, previousTerrain:+!!previousTerrain,
  });
}

function stillRelevant(q,pilots,fleet,now){
  const p=pilots[q.i],subject=pilots[q.about];
  const valid=RadioValidity({
    now, deadline:q.until, health:p.health,
    hasTrack:contact(p).tracking, hasTarget:+(p.target!=null),
    threat:+!!p.defense.incoming, subjectHealth:subject?.health??0,
    subjectThreat:+!!subject?.defense.incoming, subjectTerrain:+!!fleet[q.about]?.terrainAlert,
  });
  return valid[q.rule.gate]>0;
}

function pick(items,field,best,except){
  let seat;
  for(const [i,item] of items.entries()){
    const score=item[field];
    if(RadioPick({score,best,excluded:+(i===except)}).replace){
      best=score;
      seat=i;
    }
  }
  return seat;
}

export function teamRadio(bank,seats,clip,clock=()=>performance.now()/1000,random=Math.random){
  const manualSeat=seats.findIndex(s=>s.manual);
  const {lead}=RadioListener({manualSeat,focus:0});
  const assignments=roster(seats,bank.voices.length,lead);
  const home=seats[lead].team,wing=assignments.findIndex(a=>a.wing);
  let preview=-1,identify=()=>{};
  let team=home,channel=radio.channels[team-1],speech,transmitting;
  const voices=assignments.map(({index},seat)=>{
    const take=bank.voices[index];
    const sample={trigger:0,volume:0};
    return {take,sample,emitter:{sample:()=>sample,
      settings:{clip:clip(take.clip),mode:'once',priority:true,speech:true,spatial:false},
      onStarted(trigger){
        if(transmitting?.i===seat && sample.trigger===trigger)identify(seats[seat].name,seat===manualSeat);
      },
      onEnded(trigger){
        if(transmitting?.i!==seat || trigger!==sample.trigger)return;
        identify();
        sample.volume=0;
        sample.samples=undefined;
        transmitting=undefined;
      }}};
  });
  const emitters=voices.map(v=>v.emitter);
  const cooldown=new Map();
  let previous,lastTerrain=[],shot=0,queue=[],check=true;
  const tuned=()=>channel===radio.channels[team-1];
  function silence(){
    identify();
    queue=[];cooldown.clear();transmitting=undefined;
    for(const {sample} of voices){sample.volume=0;sample.samples=undefined;}
  }
  function tune(value){
    if(channel===value)return;
    channel=value;
    silence();
    check=tuned();
  }
  function configure(options){
    identify=options.identify;
    const first=assignments.filter(a=>a.warm).map(a=>a.index);
    speech=liveSpeech({...options,first,own:assignments[lead].index,wing:assignments[wing]?.index??-1});
    return {hasWing:wing>=0,select(key,value){
      const request=VoicePreview({lead,wing,chooseLead:+(key==='ownVoice'),
        chooseWing:+(key==='wingVoice'),chooseMode:+(key==='speechMode')});
      if(!request.accepted)return;
      silence();
      speech.select(key,value);
      preview=request.seat;
      check=Boolean(request.check);
    }};
  }
  function transmit(q){
    transmitting=q;
    const {take,sample}=voices[q.i],j=bank.events.indexOf(q.event);
    const region={first:take.cue[j],after:take.cue[j+1],check:+(q.event==='check')};
    const recorded=RadioClip({...region,samples:0});
    function play(live){
      if(transmitting!==q || sample.volume)return;
      const clip=live?RadioClip({...region,samples:live.samples.length}):recorded;
      sample.samples=live?.samples;
      sample.offset=clip.offset;
      sample.duration=clip.duration;
      sample.trigger++;
      sample.volume=formation.radioGain;
      speech?.played(live?.source??'Recorded');
    }
    const result=speech?.render(assignments[q.i].index,q.event);
    if(!result){play();return;}
    // A late render is cached for the next occurrence.
    const timer=setTimeout(play,recorded.waitMs);
    result.then(live=>{clearTimeout(timer);play(live);});
  }
  function update({arena,focus,fleet=[],restart}){
    const now=clock(),pilots=arena.pilots;
    const {receiver}=RadioListener({manualSeat,focus});
    const side=pilots[receiver].team;
    const reset=!previous || (restart??SoundFrame({elapsed:arena.elapsed,previousElapsed:previous.elapsed,
      finished:+(arena.winner!=null),wasFinished:+(previous.winner!=null),health:0,tone:0}).restart);
    const cycle=RadioCycle({team:side,previousTeam:team,restart:+reset,requestCheck:+check,
      winner:arena.winner??-1,previousWinner:previous?.winner??-1,speakerHealth:pilots[transmitting?.i]?.health??1});
    if(cycle.clearQueue){
      silence();
      if(cycle.retune)channel=radio.channels[side-1];
      team=side;shot=0;lastTerrain=[];
      for(const [i,voice] of voices.entries())voice.emitter.settings.preload=seats[i].team===team;
    }
    check=Boolean(cycle.check);
    const before=previous,terrain=lastTerrain;
    previous=arena;
    lastTerrain=fleet.map(f=>f.terrainAlert);
    const lastShot=shot;
    for(const s of arena.shots)shot=Math.max(shot,s.id);
    if(!tuned()||speech?.muted)return;
    if(transmitting && cycle.interrupt){
      identify();
      voices[transmitting.i].sample.volume=0;
      transmitting=undefined;
    }
    // Drop stale requests before duplicate suppression, even while COM2 is busy.
    if(queue.length)queue=queue.filter(q=>stillRelevant(q,pilots,fleet,now));
    const say=(i,kind,about,preview=false)=>{
      if(!seats[i])return;
      const rule=radio.rules[kind];
      const event=about==null?kind:kind+' '+seats[about].name;
      if(!bank.events.includes(event))return;
      const {scope,rank,optional}=RadioRequest({seat:i,perSeat:+rule.perSeat,priority:rule.priority,
        preview:+preview,chance:rule.chance});
      const id=scope+'.'+kind;
      const {eligible,nextAttempt,deadline}=RadioAdmission({
        team:seats[i].team,receiverTeam:team,health:pilots[i].health,
        pending:Number(queue.some(q=>q.id===id)),now,available:cooldown.get(id)??0,
        lifetime:rule.life,cooldown:rule.cooldown,
      });
      if(!eligible)return;
      cooldown.set(id,nextAttempt);
      if(optional&&!RadioDraw({chance:rule.chance,draw:random()}).accepted)return;
      queue.push({i,event,id,rule,priority:rank,about,until:deadline});
    };
    if(preview>=0){
      if(assignments[preview].named)say(preview,'check',undefined,true);
      preview=-1;
    }
    if(check){
      for(const [i,slot] of assignments.entries())if(slot.named)say(i,'check');
      check=false;
    }
    if(cycle.collect){
      const roster=pilots.map((p,seat)=>RadioReply({team:p.team,receiverTeam:team,seat,focus,
        speaker:transmitting?.i??-1,health:p.health,previousHealth:before.pilots[seat].health}));
      const ally=except=>pick(roster,'preference',0,except);
      const reply=ally();
      for(const [i,p] of pilots.entries()){
        if(roster[i].down)say(reply,'down',i);
        if(roster[i].out)say(reply,'out');
        if(!roster[i].friendly)continue;
        const calls=report(p,before.pilots[i],lastTerrain[i],terrain[i]);
        for(const [event,active] of Object.entries(calls)){
          if(!active)continue;
          if(event==='closeCall')say(ally(i),'close',i);
          else say(i,event);
        }
      }
      for(const s of arena.shots){
        const shot=SoundShot({id:s.id,seen:lastShot,missile:+!!s.missile,owner:s.owner,focus,cockpit:0,hasInterior:0});
        if(shot.launch)say(s.owner,'launch');
      }
      if(cycle.conclude){
        queue=queue.filter(q=>q.rule.finalReport);
        if(cycle.victory)say(ally(reply)??reply,'won');
      }
    }
    if(transmitting||!queue.length)return;
    const [next]=queue.splice(pick(queue,'priority',-1),1);
    transmit(next);
  }
  return {emitters,tune,configure,update,get tuned(){return tuned();},get channel(){return channel;}};
}
