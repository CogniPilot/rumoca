// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {closeSync,existsSync,fstatSync,openSync,readSync} from 'node:fs';
import {join} from 'node:path';

const header=24,summary=12;

// Every frame contains xyz, wxyz, optional joint angles and a reset age for
// each world. Only reveal a window when its final metric is visible on disk.
export function recording(directory,{worlds,steps,q0,dt}){
  const file=directory&&join(directory,'poses.bin'),width=q0.length;
  const size=steps*worlds*(width+1)*4,bytes=size+summary;
  function range(i){
    const start=header+i*bytes;
    return {start,end:start+size-1};
  }
  function read(history){
    if(!file||!existsSync(file))return 0;
    const fd=openSync(file,'r');
    try{
      const length=fstatSync(fd).size;
      if(length<header)return 0;
      const head=Buffer.alloc(header);
      if(readSync(fd,head,0,header,0)!==header||head.toString('ascii',0,8)!=='RUMLAB01'||
        head.readUInt32LE(8)!==worlds||head.readUInt32LE(12)!==steps||head.readUInt32LE(20)!==width)
        throw Error('Pose layout does not match the task');
      const updates=head.readUInt32LE(16),count=Math.floor((length-header)/bytes);
      if(!updates||length>header+updates*bytes||count<history.length)throw Error('Inconsistent recording size');
      const tail=Buffer.alloc(summary);
      while(history.length<count){
        const offset=range(history.length).end+1;
        if(readSync(fd,tail,0,summary,offset)!==summary)throw Error('Incomplete update');
        const elapsed=tail.readFloatLE(0),reward=tail.readFloatLE(4),resets=tail.readFloatLE(8);
        if(!Number.isFinite(elapsed)||!(elapsed>(history.at(-1)?.[0]??0))||!Number.isFinite(reward)||
          !Number.isInteger(resets)||resets<(history.at(-1)?.[2]??0))throw Error('Invalid training metrics');
        history.push([elapsed,reward,resets]);
      }
      return updates;
    }finally{closeSync(fd);}
  }
  return {read,window:i=>({file,range:range(i)}),bytes,dt,q0,steps};
}
