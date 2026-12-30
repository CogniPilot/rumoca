// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {createHash} from 'node:crypto';
import {existsSync,readdirSync,statSync,lstatSync,mkdirSync,writeFileSync} from 'node:fs';
import {join} from 'node:path';

const policyBytes=9178941*4;
const idFor=path=>createHash('sha256').update(path).digest('hex').slice(0,24);
const realDir=dir=>existsSync(dir)&&lstatSync(dir).isDirectory();

// Only expose policy files from known launcher runs. A checkpoint ID from a
// browser is a lookup key, never a path, executable name or command argument.
export function checkpoints({attach,output}) {
  const records=[];
  function add(dir,file,label,update){
    const path=join(dir,file);
    const info=lstatSync(path);
    if(!info.isFile()||info.size!==policyBytes)return;
    records.push({id:idFor(path),path,dir,label,update,time:info.mtimeMs});
  }
  function run(dir,label) {
    if(!realDir(dir))return;
    for(const file of readdirSync(dir)) {
      const matched=/^ema-(\d{4})\.f32$/.exec(file);
      if(matched)add(dir,file,label+' · '+Number(matched[1])+' updates',Number(matched[1]));
    }
  }
  if(attach)run(attach,'Attached run');
  if(realDir(output)){
    for(const file of readdirSync(output)){
      const dir=join(output,file);
      if(!realDir(dir))continue;
      if(/^carry-[a-zA-Z0-9]{6}$/.test(file))run(join(dir,'training'),'Run '+file.slice(6));
      if(file==='imports')for(const name of readdirSync(dir)){
        if(/^[0-9a-f]{24}\.f32$/.test(name))add(dir,name,'Imported · '+name.slice(0,8),0);
      }
    }
  }
  return records.sort((a,b)=>b.time-a.time);
}

export async function importPolicy(req,output,robot="g1"){
  if(Number(req.headers['content-length'])!==policyBytes)throw Error('Expected a '+(robot==='agibot'?'AgiBot':'G1')+' policy with 9,178,941 float32 weights.');
  const bytes=Buffer.allocUnsafe(policyBytes);
  let cursor=0;
  for await(const part of req){
    if(cursor+part.length>bytes.length)throw Error('Policy exceeds the allowed size.');
    part.copy(bytes,cursor);
    cursor+=part.length;
  }
  if(cursor!==bytes.length)throw Error('Incomplete policy file.');
  for(let i=0;i<cursor;i+=4)if(!Number.isFinite(bytes.readFloatLE(i)))throw Error('Invalid policy weight.');
  const hash=idFor(bytes);
  const dir=join(output,'imports');
  mkdirSync(dir,{recursive:true,mode:0o700});
  if(!realDir(dir))throw Error('Invalid imports directory.');
  const path=join(dir,hash+'.f32');
  if(!existsSync(path))writeFileSync(path,bytes,{flag:'wx',mode:0o600});
  if(statSync(path).size!==policyBytes)throw Error('Invalid imported policy.');
  return idFor(path);
}
