import {MicroduckSynth} from './microduck-synth.mjs';
export const periods=[0,60/58,.47619];
const resources=new URL('./microduck/Resources/chorale/',import.meta.url);
const worklets=new WeakMap();
let library;
export function loadChorale(){
  library??=fetch(new URL('robotd.wasm',resources)).then(async response=>{
    if(!response.ok)throw Error('MicroDuck robotd '+response.status);
    return WebAssembly.compile(await response.arrayBuffer());
  }).catch(error=>{library=undefined;throw error;});
  return library;
}
export function duckSeed(name){
  let hash=2166136261;
  for(let i=0;i<name.length;i++)hash=Math.imul(hash^name.charCodeAt(i),16777619);
  return hash>>>0;
}
function prepare(ctx){
  if(!ctx.audioWorklet)return Promise.resolve(false);
  if(!worklets.has(ctx))worklets.set(ctx,ctx.audioWorklet.addModule(new URL('./microduck-voice-worklet.mjs',import.meta.url)).then(()=>true,()=>false));
  return worklets.get(ctx);
}
export function duckChoirAudio(output,signal){
  const voices=new Map();
  let ctx,available;
  function stop(id){
    const voice=voices.get(id);if(!voice)return;
    voice.source.port?.postMessage(null);voice.source.onaudioprocess=null;
    voice.source.disconnect();voice.pan.disconnect();voice.gain.disconnect();voices.delete(id);
  }
  signal.addEventListener('abort',()=>{for(const id of voices.keys())stop(id);},{once:true});
  return {stop,stopMissing(active){for(const id of voices.keys())if(!active.has(id))stop(id);},
    update(id,seed,frame,position,camera,module){
      const bus=output(),eye=camera.position,dx=position.x-eye.x,dy=position.y-eye.y,dz=position.z-eye.z;
      const d=Math.hypot(dx,dy,dz);
      if(!bus||d>9){stop(id);return;}
      if(ctx!==bus.context){
        for(const id of voices.keys())stop(id);
        ctx=bus.context;available=undefined;
        const current=ctx;void prepare(ctx).then(ok=>{if(ctx===current)available=ok;});
      }
      if(available===undefined)return;
      let voice=voices.get(id);
      if(!voice){
        const pan=ctx.createStereoPanner(),gain=ctx.createGain();
        let source,send;
        if(available){
          source=new AudioWorkletNode(ctx,'microduck-voice',{numberOfInputs:0,outputChannelCount:[1],processorOptions:{module}});
          source.port.onmessage=({data})=>{voice.rms=data;};
          send=data=>source.port.postMessage(data);
        }else{
          // Insecure LAN origins lack AudioWorklet. Drive the same WASM
          // Stream from the context's buffer callback in those browsers.
          const synth=new MicroduckSynth(module);source=ctx.createScriptProcessor(1024,0,1);
          source.onaudioprocess=e=>{voice.rms=synth.render(e.outputBuffer.getChannelData(0),e.playbackTime,ctx.sampleRate);};
          send=data=>synth.set(data);
        }
        source.connect(gain).connect(pan).connect(bus);
        voice={source,send,pan,gain,next:-Infinity};voices.set(id,voice);
      }
      const {piece,part,beat,solo,pitch}=frame,key=piece+'/'+part+'/'+solo;
      if(ctx.currentTime>=voice.next||voice.key!==key||pitch){
        const period=periods[piece];
        voice.send({seed,piece,part,solo,pitch,origin:ctx.currentTime-beat*period,period});
        voice.next=ctx.currentTime+.08;voice.key=key;
      }
      const right=camera.matrixWorld.elements;
      voice.pan.pan.setTargetAtTime(Math.max(-1,Math.min(1,(dx*right[0]+dy*right[1]+dz*right[2])/Math.max(.01,d))),ctx.currentTime,.05);
      voice.gain.gain.setTargetAtTime(.85/(1+(d/3)**2),ctx.currentTime,.05);
      return voice.rms;
    }};
}

export function duckPitchAudio(output,signal){
  const audio=duckChoirAudio(output,signal);
  let module,loading,retry=0;
  return {stop:audio.stop,play(id,pitch,position,camera){
    if(!module&&!loading&&performance.now()>=retry){
      loading=loadChorale().then(m=>{module=m;}).catch(error=>{
        retry=performance.now()+5000;if(!signal.aborted)console.warn(error);
      }).finally(()=>{loading=undefined;});
    }
    if(module&&!signal.aborted)return audio.update(id,duckSeed(id),{pitch},position,camera,module);
  }};
}
