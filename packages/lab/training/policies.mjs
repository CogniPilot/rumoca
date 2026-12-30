// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {createHash} from 'node:crypto';
import {lstatSync,mkdirSync,readdirSync,readFileSync,realpathSync,writeFileSync} from 'node:fs';
import {join,sep} from 'node:path';

const pollen='Mjlab-Velocity-Flat-MicroDuck';
const formats={
  'microduck-ppo':{ext:'f32',max:4348},
  'microduck-bam':{ext:'json',max:512*1024},
  'pollen-ppo':{ext:'pt',max:16*1024*1024},
};
const digest=data=>createHash('sha256').update(data).digest('hex');
const entries=dir=>lstatSync(dir,{throwIfNoEntry:false})?.isDirectory()?readdirSync(dir):[];
const finite=v=>Number.isFinite(v)&&Number.isFinite(Math.fround(v));
const vector=(a,n)=>Array.isArray(a)&&a.length===n&&a.every(finite);
function layer(pair,inputs,outputs){
  if(!Array.isArray(pair)||pair.length!==2)return false;
  const [matrix,bias]=pair;
  return Array.isArray(matrix)&&matrix.length===inputs&&matrix.every(row=>vector(row,outputs))&&vector(bias,outputs);
}

function validate(ext,data){
  if(ext==='pt'){
    // Inspect the tensor dictionary in the pinned runner with weights_only=True.
    if(data.length>=4&&data.readUInt32LE(0)===0x04034b50)return;
  }
  if(ext==='f32'&&data.length===4348){
    for(let i=0;i<data.length;i+=4)if(!Number.isFinite(data.readFloatLE(i)))throw Error('Nonfinite PPO weight');
    return;
  }
  if(ext==='json'){
    const {actor,count}=JSON.parse(data)??{};
    const sizes=[51,64,64,14];
    if((count==null||(finite(count)&&Math.fround(count)>0))&&
      Array.isArray(actor?.net)&&actor.net.length===3&&actor.net.every((pair,i)=>layer(pair,sizes[i],sizes[i+1]))&&
      Array.isArray(actor.obs_norm)&&actor.obs_norm.length===2&&actor.obs_norm.every(row=>vector(row,51))&&actor.obs_norm[1].every(v=>v>=0))return;
  }
  throw Error('The checkpoint does not match this training task.');
}

function snapshots(folder,ext,add){
  if(ext==='pt'){
    for(const name of entries(join(folder,pollen))){
      const m=/^model_(\d+)\.pt$/.exec(name);
      if(m)add(join(folder,pollen,name),'Update '+(Number(m[1])+1));
    }
    return;
  }
  for(const name of entries(join(folder,'ckpt'))){
    const m=/^actor_(\d+)$/.exec(name);
    if(m&&Number(m[1]))add(join(folder,'ckpt',name,'policy.'+ext),'Update '+Number(m[1]));
  }
  add(join(folder,'policy.'+ext),'Final');
}

// Only discover files written inside a trainer output or an explicitly
// installed replay. A browser selection is an opaque id, never a path.
export function policies(task,output){
  const format=formats[task.kind];
  if(!format)return null;
  const {ext,max}=format;
  const root=realpathSync(join(output,task.id)),imports=join(root,'imports');
  function list(){
    const rows=new Map();
    function add(base,file,label){
      const stat=lstatSync(file,{throwIfNoEntry:false});
      if(!stat?.isFile()||!stat.size||stat.size>max||!realpathSync(file).startsWith(base+sep))return;
      if(ext==='f32'&&stat.size!==max)return;
      const id=digest(file),name=task.id+'-'+id.slice(0,10)+'.'+ext;
      rows.set(id,{id,file,label,name,time:stat.mtimeMs});
    }
    const run=(base,folder)=>snapshots(folder,ext,(file,label)=>add(base,file,label));
    if(task.sample)run(realpathSync(task.sample),task.sample);
    for(const name of entries(root)){
      if(/^run-[a-zA-Z0-9_-]+$/.test(name))run(root,join(root,name,'learner'));
    }
    for(const name of entries(imports)){
      if(/^[a-f0-9]{64}\.[a-z0-9]+$/.test(name)&&name.endsWith('.'+ext))
        add(root,join(imports,name),'Imported '+name.slice(0,6));
    }
    return Array.from(rows.values()).sort((a,b)=>b.time-a.time||a.id.localeCompare(b.id));
  }
  function resolve(id){
    const item=list().find(row=>row.id===id);
    if(!item)throw Error('Unknown checkpoint for this task');
    return item;
  }
  return {
    ext,
    index:()=>({ext,items:list().map(({id,label,name,time})=>({id,label,name,time}))}),
    resolve,
    async import(req){
      const size=Number(req.headers['content-length']);
      if(!Number.isSafeInteger(size)||size<1||size>max)throw Error('Unexpected checkpoint size');
      const parts=[];
      let length=0;
      for await(const part of req){
        length+=part.length;
        if(length>size)throw Error('Oversized checkpoint');
        parts.push(part);
      }
      if(length!==size)throw Error('Incomplete checkpoint');
      const data=Buffer.concat(parts);
      validate(ext,data);
      mkdirSync(imports,{recursive:true});
      if(realpathSync(imports)!==imports)throw Error('Invalid import directory');
      const file=join(imports,digest(data)+'.'+ext);
      try{writeFileSync(file,data,{flag:'wx',mode:0o600});}
      catch(error){
        if(error.code!=='EEXIST'||!lstatSync(file).isFile()||!data.equals(readFileSync(file)))throw error;
      }
      return resolve(digest(file)).id;
    },
  };
}
