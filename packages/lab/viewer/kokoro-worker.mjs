// Only the acoustic model runs during flight. The pack supplies the token IDs
// for each scripted line so the viewer needs neither text input nor a phonemizer.
import {labRuntime} from './modelica-gltf.mjs';
import {speechWeights} from './speech-assets.mjs';
const assets=new URL('./assets/speech/',import.meta.url);
const voices=new Map();
let ort,model,backend,radioSamples;

async function bytes(name){
  const file=new URL(name,assets);
  const response=await fetch(file,{cache:/^[a-f0-9]{64}\.bin$/.test(name)?'force-cache':'default'});
  if(!response.ok)throw Error(name+' HTTP '+response.status);
  return response.arrayBuffer();
}

async function load(device){
  postMessage({loading:device});
  const gpu=device==='webgpu';
  const manifest=JSON.parse(new TextDecoder().decode(await bytes('weights.json')));
  const buffer=await speechWeights(manifest,gpu?'gpu':'cpu',bytes);
  model=await ort.InferenceSession.create(buffer,{executionProviders:[gpu?'webgpu':'wasm']});
  backend=device;
  postMessage({ready:device});
}

async function initialize(request){
  ({radioSamples}=await labRuntime());
  ort=await import(new URL('ort.webgpu.bundle.min.mjs',assets).href);
  ort.env.logLevel='error';
  ort.env.wasm.wasmPaths=assets.href;
  ort.env.wasm.numThreads=self.crossOriginIsolated?Math.min(3,navigator.hardwareConcurrency||1):1;
  if(request!=='cpu' && navigator.gpu){
    try{
      if(await navigator.gpu.requestAdapter())return await load('webgpu');
    }catch(e){console.warn('WebGPU speech unavailable',e);}
  }
  await load('cpu');
}

async function speak({id,voice,tokens,speed,cheer}){
  if(!/^[ab][fm]_[a-z]+$/.test(voice) || !tokens?.length || tokens.length>512)throw Error('Invalid speech cue');
  if(!voices.has(voice))voices.set(voice,new Float32Array(await bytes(voice+'.bin')));
  const start=Math.min(509,Math.max(0,tokens.length-2))*256;
  const style=voices.get(voice).slice(start,start+256);
  const feeds={
    input_ids:new ort.Tensor('int64',BigInt64Array.from(tokens,BigInt),[1,tokens.length]),
    style:new ort.Tensor('float32',style,[1,256]),
    speed:new ort.Tensor('float32',Float32Array.of(speed),[1]),
  };
  const time=performance.now();
  const result=await model.run(feeds);
  let samples;
  try{
    samples=radioSamples(result.waveform.data,cheer,id);
  }catch(error){
    postMessage({id,invalid:String(error)});
    return;
  }
  postMessage({id,backend,ms:performance.now()-time,samples},[samples.buffer]);
}

let chain=Promise.resolve();
self.onmessage=({data})=>{
  chain=chain.then(async()=>{
    if(data.init)return initialize(data.init);
    try{await speak(data);}
    catch(error){
      if(backend!=='webgpu')throw error;
      console.warn('Switching voice rendering to CPU',error);
      await model.release().catch(()=>{});
      await load('cpu');
      await speak(data);
    }
  }).catch(error=>postMessage({id:data.id,error:String(error)}));
};
