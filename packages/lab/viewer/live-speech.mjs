import {VoiceCast,SpeechRequest} from './generated/flight.mjs';

export function cast(voices,own,choice,wing=-1,wingChoice){
  const bank={capacity:voices.length,own,choice:voices.indexOf(choice),wing,wingChoice:voices.indexOf(wingChoice)};
  return voices.map((_,slot)=>voices[VoiceCast({...bank,slot}).source]);
}

export function liveSpeech({own,wing,first,mode,choice,wingChoice,status,signal}){
  const pending=new Map(),cache=new Map();
  let worker,plan,voices,muted,serial=0,epoch=0;
  function route(event){
    return SpeechRequest({off:+(mode==='off'),recorded:+(mode==='recorded'),
      pending:pending.size,check:+(event==='check')});
  }
  const label=device=>device==='webgpu'?'WebGPU':'CPU';
  function stop(){
    ++epoch;
    worker?.terminate();
    worker=undefined;
    cache.clear();
    for(const request of pending.values())request.resolve();
    pending.clear();
  }
  function unavailable(error){
    console.warn('Live speech unavailable',error);
    stop();
    status('Recorded');
  }
  function receive({data}){
    if(data.error){unavailable(data.error);return;}
    if(data.loading){status('Loading Kokoro · '+label(data.loading));return;}
    if(data.ready){
      status('Kokoro · '+label(data.ready));
      return;
    }
    const job=pending.get(data.id);
    if(!job)return;
    pending.delete(data.id);
    if(data.invalid){job.resolve();console.warn('Voice rendering failed',data.invalid);return;}
    job.resolve({samples:data.samples,source:label(data.backend)+' · '+job.voice[3].toUpperCase()+job.voice.slice(4)});
  }
  function render(index,event){
    const line=plan?.scripts[index]?.[event],voice=voices?.[index];
    if(!worker || !line || !voice)return;
    const key = index+' '+voice+' '+event;
    if(cache.has(key))return cache.get(key);
    if(!route(event).submit)return;
    const promise=new Promise(resolve=>{
      const id=++serial;
      pending.set(id,{resolve,voice});
      worker.postMessage({id,voice,cheer:line.cheer,tokens:voice.startsWith('b')?line.uk:line.us,speed:line.speed});
    });
    cache.set(key,promise);
    return promise;
  }
  async function start(){
    stop();
    const request=route();
    muted=Boolean(request.muted);
    if(!request.live){status(muted?'Off':'Recorded');return;}
    const run=epoch;
    status('Loading speech');
    try{
      if(!plan){
        const r=await fetch(new URL('./assets/speech/pilots.json',import.meta.url),{signal});
        if(!r.ok)throw Error('No local speech pack');
        const scripts=await r.json();
        if(run!==epoch)return;
        plan=scripts;
      }
      voices=cast(plan.voices,own,choice,wing,wingChoice);
      worker=new Worker(new URL('./kokoro-worker.mjs',import.meta.url),{type:'module'});
      worker.onerror=e=>unavailable(e.message);
      worker.onmessage=receive;
      worker.postMessage({init:mode});
      for(const i of first)render(i,'check');
    }catch(e){if(run===epoch)unavailable(e);}
  }
  signal.addEventListener('abort',stop,{once:true});
  let initialized=start();
  return {
    render(index,event){return worker?render(index,event):initialized.then(()=>render(index,event));},
    played:status,
    get muted(){return muted;},
    select(key,value){
      if(key==='speechMode'){
        mode=value;
        initialized=start();
      }else{
        if(key==='ownVoice')choice=value;
        if(key==='wingVoice')wingChoice=value;
        if(plan)voices=cast(plan.voices,own,choice,wing,wingChoice);
      }
    }
  };
}
