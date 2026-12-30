import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';
import {cast} from '../viewer/live-speech.mjs';
import {teamRadio,voiceAssignments} from '../viewer/match-radio.mjs';
import {matchAudio} from '../viewer/match-audio.mjs';
import {radio as receiver} from '../viewer/gui-f16-deck.mjs';
import {radioBanks} from '../viewer/generated/flight.mjs';
const {voices,events,scripts,confirmations,alerts}=JSON.parse(await readFile(new URL('../generated/pilot-dialog.json',import.meta.url)));

const equipment=JSON.parse(await readFile(new URL('../../../modelica/packs/RumPakStd/Entities/F16/model.json',import.meta.url)));
const bank=radioBanks[equipment.matchRadio];
const seats=[{team:1,manual:true,name:'Falcon 1'},{team:1,name:'Falcon 2'},
  {team:2,name:'Viper 1'},{team:2,name:'Viper 2'}];
function state(elapsed=0){
  return {elapsed,pilots:seats.map(({team})=>({
    team,defense:{},lock:0,missiles:6,health:100,components:[100,100,100,100,100,100,100]
  })),shots:[],events:[]};
}
function radioFixture({spectator=false,random=()=>0}={}){
  let time=0;
  const radio=teamRadio(bank,spectator?seats.map(s=>({...s,manual:false})):seats,x=>x,()=>time,random);
  function tick(arena,focus=0,fleet=[]){
    time=arena.elapsed;
    radio.update({arena,focus,fleet});
    const voices=radio.emitters.filter(e=>e.sample().volume);
    assert.ok(voices.length<=1);
    if(!voices.length)return;
    const emitter=voices[0];
    const take=bank.voices.find(v=>v.clip===emitter.settings.clip);
    return bank.events[take.cue.indexOf(Math.round(emitter.sample().offset*100))]+' '+radio.emitters.indexOf(emitter);
  }
  const end=i=>radio.emitters[i].onEnded(radio.emitters[i].sample().trigger);
  return {radio,tick,end};
}

test('match audio requires a declared radio component and rejects inline cue tables',()=>{
  for(const matchRadio of [bank,'unknown','constructor','',null]){
    assert.throws(()=>matchAudio({equipment:{matchRadio}},seats),/Unknown match radio component/);
  }
});

test('every recorded seat has the same event order as the live scripts and a distinct fallback',()=>{
  assert.deepEqual(bank.events,events);
  assert.equal(bank.events.length,44);
  assert.equal(confirmations.length,2);
  assert.equal(alerts.length,11);
  for(const {clip,text,voice,speed} of alerts){
    assert.match(clip,/^alert-[a-z-]+$/);
    assert.ok(text.length && voices.includes(voice) && speed>0);
  }
  for(const {clip,text,voice,speed} of confirmations){
    assert.ok(equipment.matchAudio.some(row=>row.clip==='audio/'+clip+'.opus'));
    assert.ok(text.length && voices.includes(voice) && speed>0);
  }
  assert.equal(scripts[1].incoming.speed,1.17);
  assert.equal(scripts[1].won.cheer,true);
  assert.equal(scripts[0].won.cheer,false);
  assert.deepEqual(new Set(Object.keys(receiver.rules)),new Set(events.map(e=>e.split(' ')[0])));
  for(const {priority,life,chance,cooldown} of Object.values(receiver.rules)){
    assert.ok(Number.isInteger(priority) && priority>=0 && chance>=0 && chance<=1);
    assert.ok(life>0 && cooldown>=0);
  }
  assert.equal(new Set(bank.voices.map(v=>v.clip)).size,8);
  for(const [i,actor] of voices.entries()){
    const {clip,cue}=bank.voices[i];
    assert.equal(clip,'audio/com2-'+actor.replace('_','-')+'.opus');
    assert.equal(cue.length,events.length+1);
    assert.equal(cue[0],0);
    events.forEach((ev,n)=>{
      assert.ok(cue[n+1]>cue[n]);
      assert.doesNotMatch(scripts[i][ev].text,/\b(he|him|his|her|she|hers)\b/i);
    });
  }
  assert.equal(scripts[1]['down Falcon 1'].text,'They got Falcon one!');
  assert.match(scripts[1]['close Falcon 1'].text,/cutting it a bit close/);
  assert.equal(voices[0],'am_michael');
});

test('choosing the voice of an existing actor swaps roles, including uneven teams',()=>{
  const all=voices;
  for(const voice of all){
    const result=cast(all,0,voice);
    assert.equal(result[0],voice);
    assert.equal(new Set(result).size,all.length);
  }
  const slots=voiceAssignments(Array.from({length:8},(_,i)=>({team:i===1?2:1})),8);
  assert.equal(slots[1].index,4);
  assert.equal(new Set(slots.map(v=>v.index)).size,8);
  assert.equal(slots.filter(v=>!v.named).length,3);
});

test('all two-team rosters reserve named seats before borrowing spare voices',()=>{
  for(let capacity=1;capacity<=8;capacity++){
    for(let mask=0;mask<2**capacity;mask++){
      const roster=Array.from({length:capacity},(_,i)=>({team:(mask>>i&1)+1}));
      const slots=voiceAssignments(roster,capacity);
      const seen=[0,0,0],half=Math.floor(capacity/2);
      assert.equal(new Set(slots.map(s=>s.index)).size,capacity);
      const free=Array.from({length:capacity},(_,i)=>i).filter(i=>!slots.some(s=>s.named&&s.index===i));
      for(const [i,{team}] of roster.entries()){
        const n=seen[team]++;
        assert.equal(slots[i].named,n<half);
        assert.equal(slots[i].index,n<half?(team-1)*half+n:free.shift());
      }
    }
  }
  assert.throws(()=>voiceAssignments(seats,2),/Not enough voices/);
});

test('a queued report expires while the channel is busy and cannot block a fresh lock',()=>{
  let rolls=0;
  const {tick,end}=radioFixture({random:()=>{rolls++;return 0;}});
  assert.equal(tick(state()),'check 0');
  const lock=time=>{
    const frame=state(time);
    frame.pilots[1].lock=1;
    return frame;
  };
  assert.equal(tick(lock(1)),'check 0');
  assert.equal(tick(state(2)),'check 0');
  assert.equal(tick(lock(11)),'check 0');
  end(0);
  assert.equal(tick(lock(11.1)),'tracking 1');
  assert.equal(rolls,2);
});

test('a queued terrain recovery is withdrawn when the named pilot is in danger again',()=>{
  const {tick,end}=radioFixture();
  tick(state());
  tick(state(1),0,[{terrainAlert:true}]);
  tick(state(1.1),0,[{terrainAlert:false}]);
  end(0);
  assert.equal(tick(state(1.2),0,[{terrainAlert:true}]),'check 1');
  end(1);
  assert.equal(tick(state(1.3),0,[{terrainAlert:true}]),undefined);
});

test('a pilot waits for playback completion regardless of wall time or spectator camera',()=>{
  const {radio,tick,end}=radioFixture();
  assert.equal(tick(state()),'check 0');
  assert.equal(tick(state(12),2),'check 0');
  assert.equal(radio.channel,2);
  end(0);
  assert.equal(tick(state(12.1),3),'check 1');
  radio.tune(3);
  assert.equal(tick(state(13),2),undefined);
  radio.tune(2);
  assert.equal(tick(state(14)),'check 0');
  radio.emitters[0].onEnded(1);
  assert.equal(tick(state(15)),'check 0');
  assert.equal(tick(state(0)),'check 0');
  assert.equal(radio.emitters[0].sample().trigger,3);
});

test('spectator team changes cancel the old call and never create cross-team radio checks',()=>{
  const {radio,tick}=radioFixture({spectator:true});
  assert.equal(tick(state(),2),'check 2');
  assert.equal(radio.channel,3);
  assert.equal(tick(state(1),0),undefined);
  assert.equal(radio.channel,2);
  const a=state(2);
  a.pilots[3].defense.incoming=true;
  assert.equal(tick(a,1),undefined);
  const b=structuredClone(a);
  b.pilots[0].health=0;
  assert.equal(tick(b,1),'down Falcon 1 1');
  assert.equal(tick(state(0),2),'check 2');
});

test('one surviving teammate names the lost pilot and an emergency takes priority',()=>{
  const {tick,end}=radioFixture();
  tick(state());
  const b=state(1);
  b.pilots[0].health=0;
  assert.equal(tick(b),'down Falcon 1 1');
  end(1);
  const c=structuredClone(b);
  c.elapsed=2;c.pilots[1].defense.incoming=true;
  assert.equal(tick(c),'incoming 1');
});

test('terrain banter waits until clear, addresses the right pilot and only rolls once',()=>{
  let rolls=0;
  const {tick,end}=radioFixture({random:()=>{rolls++;return .1;}});
  tick(state());end(0);tick(state(.01));end(1);
  assert.equal(tick(state(1),0,[{terrainAlert:true}]),undefined);
  assert.equal(tick(state(1.3),0,[{terrainAlert:false}]),'close Falcon 1 1');
  end(1);
  tick(state(2),0,[{terrainAlert:true}]);
  assert.equal(tick(state(3),0,[{terrainAlert:false}]),undefined);
  assert.equal(rolls,1);
});

test('an optional call skipped by chance is not retried on the next frame',()=>{
  let rolls=0;
  const {tick,end}=radioFixture({random:()=>{rolls++;return .999;}});
  tick(state());end(0);tick(state(.01));end(1);
  for(const time of [1,2,3,4,5]){
    const a=state(time);a.pilots[0].target=2;
    assert.equal(tick(a),undefined);
  }
  assert.equal(rolls,1);
});

test('release sounds follow committed events, and voice confirmation is for the cockpit owner',()=>{
  const audio=matchAudio({entity:{id:'Entities.F16.F16'},equipment:{matchAudio:equipment.matchAudio}},seats);
  const arena=state(),fleet=seats.map(()=>({poses:new Float32Array([0,0,0,0,0,0,1])}));
  const heard=name=>audio.emitters.filter(e=>e.settings.clip.pathname.split('/').at(-1).replace(/\.(opus|wav)$/,'')===name)
    .reduce((sum,e)=>sum+e.sample().trigger,0);
  audio.view('cockpit');
  arena.events=['chaff','flares','chaff'].map((kind,i)=>({kind,id:i+1,plane:i===2?1:0,position:[1,2,3]}));
  for(let i=0;i<2;i++)audio.update({arena,focus:0,fleet});
  assert.equal(heard('chaff'),2);
  assert.equal(heard('flares'),1);
  assert.equal(heard('alert-chaff'),1);
  assert.equal(heard('alert-flare'),1);
  arena.events.push({kind:'flares',plane:1,id:4,position:[1,2,3]});
  audio.update({arena,focus:1,fleet});
  assert.equal(heard('alert-flare'),1);
  audio.voiceEnabled(()=>false);
  arena.events.push({kind:'flares',plane:0,id:5,position:[1,2,3]});
  audio.update({arena,focus:0,fleet});
  assert.equal(heard('flares'),3);
  assert.equal(heard('alert-flare'),1);
});

test('gun cadence, seeker cues and cockpit routes follow the committed listener frame',()=>{
  const audio=matchAudio({entity:{id:'Entities.F16.F16'},equipment:{matchAudio:equipment.matchAudio}},seats);
  const arena=state(),fleet=seats.map(()=>({poses:new Float32Array([0,0,0,0,0,0,1])}));
  const frame=elapsed=>{
    arena.elapsed=elapsed;
    audio.update({arena,focus:0,fleet});
  };
  const sources=file=>audio.emitters.filter(e=>e.settings.clip.pathname.endsWith('/'+file));
  const heard=file=>sources(file).reduce((sum,e)=>sum+e.sample().trigger,0);
  const lock=()=>sources('lock.opus')[0].sample().volume;
  const origin=[0,10,0];
  audio.view('cockpit');
  Object.assign(arena.pilots[0],{flash:1,tone:2});
  arena.shots=[{id:16777216,missile:true,owner:0,origin}];
  arena.events=[{id:1,plane:0,kind:'burst',part:0,position:origin}];
  frame(0);frame(.679);
  assert.ok(lock()>0);
  assert.equal(heard('cannon.opus'),1);
  assert.equal(heard('cabin-hit.opus'),1);
  assert.equal(heard('cabin-launch.opus'),1);
  arena.shots.push({id:16777217,missile:true,owner:1,origin});
  frame(.68);
  assert.equal(heard('cannon.opus'),2);
  assert.equal(heard('launch.opus'),1);
  arena.pilots[0].flash=0;
  frame(.7);
  arena.pilots[0].flash=1;
  arena.winner=1;
  frame(.72);
  assert.equal(heard('cannon.opus'),3);
  assert.equal(lock(),0);
  audio.view('chase');
  arena.winner=null;
  arena.shots=[{id:1,missile:true,owner:0,origin}];
  arena.events=[];
  frame(.72);
  assert.equal(heard('cannon.opus'),4);
  assert.equal(heard('launch.opus'),2);
  arena.pilots[0].health=0;
  frame(.75);
  assert.equal(lock(),0);
});

test('COM2 clips preserve centisecond boundaries and live speech deadlines',async()=>{
  const {RadioClip,RadioContact}=await import('../viewer/generated/flight.mjs');
  const take={first:105,after:312,samples:0,check:1};
  assert.deepEqual(RadioClip(take),{offset:1.05,duration:2.07,waitMs:24000});
  assert.deepEqual(RadioClip({...take,samples:36000,check:0}),{offset:0,duration:1.5,waitMs:900});
  assert.deepEqual(RadioContact({lock:1,missiles:0,flash:1}),{tracking:0,firing:1});
  assert.deepEqual(RadioContact({lock:1,missiles:1,flash:0}),{tracking:1,firing:0});
});

test('a free wingman reports a recovery before the focused seat',()=>{
  const roster=[seats[0],seats[1],{team:1,name:'Falcon 3'},seats[2]];
  const radio=teamRadio(bank,roster,x=>x,()=>0,()=>0);
  const tick=(t,terrain)=>{
    const arena=state(t);
    arena.pilots[2].team=1;
    radio.update({arena,focus:0,fleet:[{},{terrainAlert:terrain}]});
    return radio.emitters.findIndex(e=>e.sample().volume);
  };
  for(let i=0;i<3;i++){
    assert.equal(tick(i,false),i);
    radio.emitters[i].onEnded(radio.emitters[i].sample().trigger);
  }
  assert.equal(tick(3,true),-1);
  assert.equal(tick(4,false),2);
});

test('radio handoffs suppress stale transitions while restarts request fresh checks',async()=>{
  const {RadioCycle,RadioListener}=await import('../viewer/generated/flight.mjs');
  assert.deepEqual(RadioListener({manualSeat:1,focus:3}),{lead:1,receiver:1});
  assert.deepEqual(RadioListener({manualSeat:-1,focus:3}),{lead:0,receiver:3});
  const step={team:2,previousTeam:1,restart:0,requestCheck:0,winner:-1,previousWinner:-1,speakerHealth:100};
  assert.deepEqual(RadioCycle(step),{retune:1,clearQueue:1,check:0,collect:0,conclude:0,victory:0,interrupt:0});
  assert.equal(RadioCycle({...step,restart:1}).check,1);
  const end={...step,previousTeam:2,winner:2,speakerHealth:0};
  assert.deepEqual(RadioCycle(end),{retune:0,clearQueue:0,check:0,collect:1,conclude:1,victory:1,interrupt:1});
  assert.equal(RadioCycle({...end,previousWinner:2}).conclude,0);
});

test('radio ranking keeps ties in arrival order and a missed draw cannot bypass cooldown',async()=>{
  const {RadioRequest,RadioDraw,RadioPick}=await import('../viewer/generated/flight.mjs');
  const request={seat:3,perSeat:0,priority:2,preview:0,chance:0.25};
  assert.deepEqual(RadioRequest(request),{scope:-1,rank:2,optional:1});
  assert.deepEqual(RadioRequest({...request,perSeat:1,preview:1}),{scope:3,rank:6,optional:1});
  assert.equal(RadioDraw({chance:0.25,draw:0.25}).accepted,0);
  assert.equal(RadioDraw({chance:0.25,draw:0.249}).accepted,1);
  assert.equal(RadioPick({score:2,best:2,excluded:0}).replace,0);
  assert.equal(RadioPick({score:3,best:2,excluded:1}).replace,0);
  assert.equal(RadioPick({score:3,best:2,excluded:0}).replace,1);
});

test('formation status prioritizes defensive actions, loss and the end of a match',async()=>{
  const {MatchStatus,MatchDamage,MatchNotice}=await import('../viewer/generated/flight.mjs');
  const p={seat:0,focus:0,health:100,hit:0,burning:0,masked:0,incoming:1,winner:-1,tone:2};
  assert.deepEqual(MatchStatus(p),{active:1,current:1,highlight:0,status:1,observer:0,result:-1,cue:2});
  assert.equal(MatchStatus({...p,masked:0.5}).status,2);
  assert.equal(MatchStatus({...p,masked:0.5,burning:0.1}).status,3);
  assert.deepEqual(MatchStatus({...p,health:0,burning:1,hit:0.1}),{
    active:0,current:1,highlight:1,status:4,observer:2,result:-1,cue:0,
  });
  assert.equal(MatchStatus({...p,seat:2,focus:2}).observer,1);
  assert.deepEqual(MatchStatus({...p,winner:0}),{active:1,current:1,highlight:0,status:1,observer:1,result:0,cue:0});
  assert.equal(MatchDamage({health:100}).show,0);
  assert.equal(MatchDamage({health:99}).show,1);
  const notice={focus:0,winner:-1,openedMs:100,nowMs:2700,duration:2.6};
  assert.equal(MatchNotice(notice).visible,1);
  for(const change of [{focus:1},{winner:0},{nowMs:2701},{openedMs:-1}]){
    assert.equal(MatchNotice({...notice,...change}).visible,0);
  }
});

test('a wingman can take the displaced voice or the same choice without duplicating a pilot',()=>{
  const voices=['A','B','C','D'];
  assert.deepEqual(cast(voices,0,'C',1,'A'),['C','A','B','D']);
  assert.deepEqual(cast(voices,0,'C',1,'C'),['B','C','A','D']);
  assert.deepEqual(cast(voices,0,'missing',-1,'A'),voices);
  assert.deepEqual(cast(voices,0,'C',-1,'A'),['C','B','A','D']);
  assert.deepEqual(voices,['A','B','C','D']);
});

test('live speech checks may warm a busy cast but muted and recorded modes never synthesize',async()=>{
  const {SpeechRequest,VoicePreview}=await import('../viewer/generated/flight.mjs');
  const request={off:0,recorded:0,pending:2,check:0};
  assert.equal(SpeechRequest({...request,pending:1}).submit,1);
  assert.equal(SpeechRequest(request).submit,0);
  assert.equal(SpeechRequest({...request,check:1}).submit,1);
  assert.deepEqual(SpeechRequest({...request,check:1,off:1}),{muted:1,live:0,submit:0});
  assert.deepEqual(SpeechRequest({...request,check:1,recorded:1}),{muted:0,live:0,submit:0});
  const roles={lead:2,wing:3,chooseLead:0,chooseWing:0,chooseMode:0};
  assert.equal(VoicePreview(roles).accepted,0);
  assert.equal(VoicePreview({...roles,chooseLead:1}).seat,2);
  assert.equal(VoicePreview({...roles,chooseWing:1}).seat,3);
  assert.deepEqual(VoicePreview({...roles,chooseMode:1}),{accepted:1,seat:-1,check:1});
});
