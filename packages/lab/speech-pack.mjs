import {readFile,stat} from 'node:fs/promises';
import {join} from 'node:path';
import {largestFile} from '../asset-site/site.mjs';
import {parts} from './viewer/speech-assets.mjs';

// Keep build caches and stale voices out of both static and development sites.
export async function addSpeech(add,dir){
  if(!dir)return;
  const files=new Map();
  async function include(name){
    const file=join(dir,name);
    const info=await stat(file);
    if(!info.isFile() || info.size===0 || info.size>largestFile)throw Error('Invalid speech asset '+name);
    files.set(name,file);
    return info.size;
  }
  const json=async name=>{
    await include(name);
    return JSON.parse(await readFile(files.get(name),'utf8'));
  };
  const manifest=await json('weights.json');
  for(const device of ['cpu','gpu']){
    const {length,chunks}=parts(manifest,device);
    let size=0;
    for(const chunk of chunks)size+=await include(chunk);
    if(size!==length)throw Error('Incorrect size for '+device+' speech data');
  }
  const {voices,scripts}=await json('pilots.json');
  if(!Array.isArray(voices)||!voices.length||scripts?.length!==voices.length ||
      new Set(voices).size!==voices.length)throw Error('Invalid voice assignments');
  for(const name of voices){
    if(!/^[ab][fm]_[a-z]+$/.test(name))throw Error('Invalid speaker');
    await include(name+'.bin');
  }
  for(const name of ['ort.webgpu.bundle.min.mjs','ort-wasm-simd-threaded.jsep.wasm',
    'ort-wasm-simd-threaded.jsep.mjs','LICENSE-Kokoro.txt','LICENSE-ONNX.txt','ThirdPartyNotices.txt']){
    await include(name);
  }
  for(const [name,file] of files)add('assets/speech/'+name,{source:'speech',file});
}
