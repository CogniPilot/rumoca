// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

// Serve training samples and measured trajectories in the standard Rumoca Lab monitor.
import {readFileSync} from 'node:fs';
import {join,basename,resolve} from 'node:path';
import {parseArgs} from 'node:util';
import {endianness} from 'node:os';
import {serveLab,stream} from '../../../packages/lab/training/host.mjs';
import {catalog} from '../../../packages/lab/training/catalog.mjs';
import {duck} from '../../../packages/lab/training/tasks.mjs';
import {pollenRecording,writePollenPose} from '../../../packages/lab/training/pollen.mjs';
import {runCodegen} from '../../../packages/lab/build-weather-runtime.mjs';

const options=Object.fromEntries(['site','views','run','port','control','training'].map(k=>[k,{type:'string'}]));
const {values}=parseArgs({options});
if(!values.site||(!values.run&&!values.training)||(values.control&&!values.run))
  throw Error('Expected --site with --training or --run [--control]');
const run=resolve(values.run??values.training),views=resolve(values.views??join(run,'views'));
if(!values.views)runCodegen(['--training-only','--output',views]);
const task=catalog(views).get('pollen');
if(!task)throw Error('Missing Pollen task in the installed source pack');
const json=(dir,...parts)=>JSON.parse(readFileSync(join(dir,...parts),'utf8'));
const experiment=values.run?json(run,'run.json'):null;

function trajectory(folder,key,kind){
  const {worlds,steps,speed,checkpoint,checkpoint_sha256}=json(folder,'run.json');
  if(checkpoint_sha256!==experiment.checkpoint_sha256||worlds!==experiment.worlds||
     steps!==experiment.steps||(kind==='stop'&&speed!==0))
    throw Error('Expected the same policy and budget for the zero-speed control');
  const dt=task.dt/4,frames=steps*4+1;
  if(!Number.isInteger(worlds)||worlds<1||!Number.isInteger(steps)||steps<1||
     !Number.isFinite(speed)||!json(folder,'paired.json').qpos)throw Error('Invalid checkpoint run');
  function floats(...parts){
    const raw=readFileSync(join(folder,...parts));
    if(endianness()==='BE')raw.swap32();
    return new Float32Array(raw.buffer,raw.byteOffset,raw.length/4);
  }
  const metrics=json(folder,key,'metrics.json');
  const data=floats(key,'qpos.bin'),origins=floats(key,'initial','env_origins.bin');
  if(data.length!==frames*worlds*22||origins.length!==3*worlds||metrics.worlds!==worlds||
     Math.abs(metrics.seconds-(frames-1)*dt)>1e-6)throw Error('Inconsistent trajectory');
  const poses=new Float32Array(data.length);
  for(let offset=0;offset<data.length;offset+=22){
    const i=offset/22%worlds;
    writePollenPose(poses,offset,data,offset,origins[3*i],origins[3*i+1]);
    poses[offset+21]=1;
  }
  const packet=Buffer.from(poses.buffer);
  if(endianness()==='BE')packet.swap32();
  const reference=key==='warp';
  const info={...task,id:kind+'-'+key,title:kind==='walk'?'Walking':'Zero speed',method:'Frozen PPO',phase:'Replay',reference,
    engine:reference?'MuJoCo Warp 3.8.1':'Rumoca CUDA',steps:frames,dt,
    description:'Pollen '+basename(checkpoint)+' · '+speed+' m/s forward · zero turn command'};
  const evaluation={
    stats:[{label:'Upright',value:metrics.upright+' / '+worlds},
      {label:'Forward speed',value:metrics.median_body_speed_mps.toFixed(3)+' m/s'},
      {label:'Heading drift',value:metrics.median_abs_turn_deg.toFixed(1)+'°'}],
    detail:'Median of '+metrics.median_support_switches+' changes of support foot. Median displacement along the initial heading was '+metrics.median_forward_m.toFixed(2)+' m.',
    note:'Speed follows the body heading. Drift is the absolute change in heading. Values are medians across all worlds. No resets or learning.'};
  const status={...info,worlds,history:[],evaluation,watch:true,run:1,
    q0:pollenRecording(null,worlds,1).q0,rig:{...duck.rig,spacing:Math.max(duck.rig.spacing,metrics.seconds*Math.abs(speed))}};
  return {
    info:()=>({...info}),files:[],busy:()=>false,stop(){},
    request(req,res,url){
      const path=url.pathname.split('/').at(-1);
      if(req.method!=='GET'){res.writeHead(405);return res.end();}
      if(path==='mesh')return stream(req,res,duck.mesh);
      if(path==='status'){
        res.writeHead(200,{'Content-Type':'application/json'});
        return res.end(JSON.stringify(status));
      }
      if(path==='window'&&url.searchParams.get('i')==='0'){
        res.writeHead(200,{'Content-Type':'application/octet-stream','Content-Length':packet.length});
        return res.end(packet);
      }
      res.writeHead(404);res.end();
    },
  };
}
function training(folder){
  const {worlds:trainingWorlds,record_worlds:worlds,updates,start_update:offset=0}=json(folder,'run.json');
  if(!Number.isSafeInteger(trainingWorlds)||trainingWorlds<worlds)throw Error('Invalid training batch');
  const source=pollenRecording(folder,worlds,updates,trainingWorlds),poses=[],history=[];
  const info={...task,id:'train-rumoca',title:'Flat walking',method:'PPO',reference:false,
    engine:'Rumoca CUDA',steps:source.steps,dt:source.dt,
    description:'Pollen flat walking · 15 motors · velocity and head commands'};
  function status(){
    source.read(poses);
    if(poses.length>history.length){
      // The recorder publishes the pose index before the full-batch metrics.
      const lines=readFileSync(join(folder,'metrics.jsonl'),'utf8').split('\n');
      while(history.length<Math.min(lines.length-1,poses.length)){
        const i=history.length,row=JSON.parse(lines[i]);
        if(row.update!==offset+i+1||row.elapsed!==poses[i][0]||row.steps!==(i+1)*trainingWorlds*source.steps||
          !Number.isFinite(row.mean_reward)||!Number.isSafeInteger(row.terminations)||row.terminations<0)
          throw Error('Inconsistent training metrics');
        history.push([row.elapsed,row.mean_reward,(history.at(-1)?.[2]??0)+row.terminations]);
      }
    }
    return {...info,worlds,trainingWorlds,updates,readOnly:true,watch:true,run:1,
      phase:history.length===updates?'Replay':'Training',q0:source.q0,rig:duck.rig,history};
  }
  return {
    info:()=>({...info}),files:[],busy:()=>false,stop(){},
    request(req,res,url){
      const path=url.pathname.split('/').at(-1);
      if(req.method!=='GET'){res.writeHead(405);return res.end();}
      if(path==='mesh')return stream(req,res,duck.mesh);
      if(path==='status'){
        const response=JSON.stringify(status());
        res.writeHead(200,{'Content-Type':'application/json','Cache-Control':'no-store'});
        return res.end(response);
      }
      const key=url.searchParams.get('i');
      if(path==='window'&&/^(0|[1-9]\d*)$/.test(key)&&Number(key)<history.length){
        const bytes=source.window(Number(key));
        res.writeHead(200,{'Content-Type':'application/octet-stream','Content-Length':bytes.length});
        return res.end(bytes);
      }
      res.writeHead(404);res.end();
    },
  };
}
const engines=['rumoca','warp'];
const recordings=values.training?[training(resolve(values.training))]:[];
if(values.run)recordings.push(...engines.map(key=>trajectory(run,key,'walk')));
if(values.control)recordings.push(...engines.map(key=>trajectory(resolve(values.control),key,'stop')));
serveLab({site:values.site,views,output:run,port:Number(values.port??48659),recordings});
