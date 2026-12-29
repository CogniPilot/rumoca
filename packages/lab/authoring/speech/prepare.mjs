// Build a self-contained, optional browser speech pack. Fetched weights are
// cached outside the pack and published in parts small enough for static hosts.
import {createHash} from 'node:crypto';
import {createRequire} from 'node:module';
import {copyFile,mkdir,readFile,writeFile,rename} from 'node:fs/promises';
import {dirname,join,resolve} from 'node:path';
import {fileURLToPath} from 'node:url';
import {largestFile} from '../../../asset-site/site.mjs';

if(!process.argv[2])throw Error('Pass an output folder for the speech pack');
const out=resolve(process.argv[2]);
const base=dirname(fileURLToPath(import.meta.url));
const recording=process.argv[3]==='--record';
const tools=recording?resolve(process.argv[4]):base;
const modules=join(tools,'node_modules');
const cache=join(modules,'.cache/kokoro');
await mkdir(out,{recursive:true});
await mkdir(join(cache,'onnx'),{recursive:true});
const hub='https://huggingface.co/onnx-community/Kokoro-82M-v1.0-ONNX/resolve/1939ad2a8e416c0acfeecc08a694d14ef25f2231/';
const runtime='https://raw.githubusercontent.com/microsoft/onnxruntime/89f8206ba4f1c22c39e0297fb55272e8ce8cd7d0/';
const hash=data=>createHash('sha256').update(data).digest('hex');

async function source(name,url,expected){
  const file=join(cache,name);
  let data=await readFile(file).catch(()=>null);
  if(data && hash(data)===expected)return data;
  console.log('Fetching '+name);
  const response=await fetch(url,{signal:AbortSignal.timeout(180000)});
  if(!response.ok)throw Error(name+' HTTP '+response.status);
  data=Buffer.from(await response.arrayBuffer());
  if(hash(data)!==expected)throw Error('Unexpected digest for '+name);
  const tmp=file+'.'+process.pid;
  await writeFile(tmp,data);
  await rename(tmp,file);
  return data;
}

async function weights(name,digest){
  const data=await source('onnx/'+name,hub+'onnx/'+name,digest);
  const chunks=[];
  for(let i=0;i<data.length;i+=largestFile){
    const part=data.subarray(i,i+largestFile);
    const file=hash(part)+'.bin';
    await writeFile(join(out,file),part);
    chunks.push(file);
  }
  return {length:data.length,chunks};
}
const cpuDigest='fbae9257e1e05ffc727e951ef9b9c98418e6d79f1c9b6b13bd59f5c9028a1478';
await source('tokenizer.json',hub+'tokenizer.json','77a02c8e164413299b4b4c403b14f8e0e1c1b727db4d46a09d6327b861060a34');
await source('tokenizer_config.json',hub+'tokenizer_config.json','be1cb066d6ef6b074b3f15e6a6dd21ac88ff3cdaedf325f0aaed686c70f75d20');
await source('config.json',hub+'config.json','df34b4f930b23447cd4dc410fabfb42eb3f24e803e6c3f97d618fb359380a36f');
// The pronunciations for both accents share the Modelica script and cast.
async function phonemize(){
  const require=createRequire(import.meta.url);
  const {KokoroTTS}=require('kokoro-js');
  const {AutoTokenizer}=require('@huggingface/transformers');
  const tokens=await AutoTokenizer.from_pretrained(cache,{local_files_only:true});
  const tokenizer=new KokoroTTS(null,tokens);
  tokenizer.generate_from_ids=async ids=>Array.from(ids.data,Number);
  const {voices,scripts}=JSON.parse(await readFile(join(base,'../../generated/pilot-dialog.json'),'utf8'));
  for(const part of scripts){
    for(const row of Object.values(part)){
      row.us=await tokenizer.generate(row.text,{voice:'am_michael'});
      row.uk=await tokenizer.generate(row.text,{voice:'bf_emma'});
      if(!row.us.length || !row.uk.length)throw Error('Could not phonemize '+row.text);
    }
  }
  await writeFile(join(out,'pilots.json'),JSON.stringify({voices,scripts}));
  return voices;
}

async function publish(){
  const gpu=await weights('model.onnx','8fbea51ea711f2af382e88c833d9e288c6dc82ce5e98421ea61c058ce21a34cb');
  const cpu=await weights('model_quantized.onnx',cpuDigest);
  await writeFile(join(out,'weights.json'),JSON.stringify({gpu,cpu}));
  const voices=await phonemize();
  for(const voice of voices){
    const file=voice+'.bin';
    await copyFile(join(modules,'kokoro-js/voices',file),join(out,file));
  }
  for(const file of ['ort.webgpu.bundle.min.mjs','ort-wasm-simd-threaded.jsep.wasm','ort-wasm-simd-threaded.jsep.mjs']){
    await copyFile(join(modules,'onnxruntime-web/dist',file),join(out,file));
  }
  await copyFile(join(modules,'kokoro-js/LICENSE'),join(out,'LICENSE-Kokoro.txt'));
  await writeFile(join(out,'LICENSE-ONNX.txt'),await source('ort-LICENSE',runtime+'LICENSE',
    '2f07c72751aed99790b8a4869cf2311df85a860b22ded05fa22803587a48922c'));
  await writeFile(join(out,'ThirdPartyNotices.txt'),await source('ort-ThirdPartyNotices.txt',runtime+'ThirdPartyNotices.txt',
    'e9e90971a8e75a9a8ac0c6412e29c1202d079998389915aa485f46c816c3b4cc'));
  console.log('Speech pack ready in '+out);
}

async function record(){
  await source('onnx/model_quantized.onnx',hub+'onnx/model_quantized.onnx',cpuDigest);
  const require=createRequire(join(tools,'package.json'));
  const {KokoroTTS}=require('kokoro-js');
  const {AutoTokenizer,StyleTextToSpeech2Model}=require('@huggingface/transformers');
  const tokenizer=await AutoTokenizer.from_pretrained(cache,{local_files_only:true});
  const net=await StyleTextToSpeech2Model.from_pretrained(cache,{local_files_only:true,
    device:'cpu',dtype:'q8',session_options:{intraOpNumThreads:1,interOpNumThreads:1}});
  const model=new KokoroTTS(net,tokenizer);
  const takes=JSON.parse(await readFile(join(out,'takes.json'),'utf8'));
  for(const {text,voice,speed,file} of takes){
    const take=await model.generate(text,{voice,speed});
    if(!/^[0-9a-f]{64}\.(pcm|wav)$/.test(file))throw Error('Invalid take filename');
    const path=join(out,file);
    if(file.endsWith('.wav'))await take.save(path);
    else await writeFile(path,take.audio);
  }
}

if(recording)await record();
else await publish();
