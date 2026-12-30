// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {spawn} from 'node:child_process';
import {closeSync,existsSync,mkdirSync,mkdtempSync,openSync,statfsSync} from 'node:fs';
import {join} from 'node:path';
import {logTail,progress} from './progress.mjs';

function stopGroup(child){
  // A reference runner may launch its learner as another process.
  if(process.platform==='win32'||!child.pid)return child.kill();
  try{process.kill(-child.pid,'SIGTERM');}
  catch(err){if(err.code!=='ESRCH')throw err;}
}

// The browser chooses an advertised task and budget. All paths, executables
// and arguments come from the local deployment.
export class Session {
  constructor(task,output){
    this.task=task;
    this.output=join(output,task.id);
    mkdirSync(this.output,{recursive:true});
    this.run=0;
    const folder=task.sample;
    this.phase=folder?'Replay':'Ready';
    this.reset(folder,task.lengths[0],true);
    if(folder){
      this.updates=this.source.read(this.history);
      if(!this.history.length)throw Error('No complete windows in '+folder);
    }
  }
  reset(folder,updates,watch){
    this.problem='';
    this.history=[];
    this.summary=null;
    this.folder=folder;
    this.updates=updates;
    this.watch=watch;
    this.source=this.task.source(folder,updates);
  }
  info(){
    const {id,model,name,world,title,method,engine,description,reference}=this.task;
    return {id,model,name,world,title,method,engine,description,reference,phase:this.phase};
  }
  sync(){
    if(this.watch&&this.folder){
      const count=this.source.read(this.history);
      if(count&&this.run&&count!==this.updates)throw Error('Wrong training budget in recording');
      if(this.phase==='Starting'&&this.history.length)this.phase='Training';
    }
  }
  status(){
    this.sync();
    const {run,phase,problem,watch,summary,history,updates}=this;
    const {worlds,seed,rig,lengths,rewardScale}=this.task;
    const {steps,dt,q0}=this.source;
    let status={};
    if(this.child&&phase!=='Stopping'&&(!watch||!history.length)){
      const detail=this.task.detail?logTail(join(this.folder,this.task.detail)):undefined;
      status=progress(logTail(this.log),detail);
      status.wall=(performance.now()-this.start)/1000;
      if(status.completed)this.phase='Training';
    }
    return {...this.info(),...status,warmStart:this.warmStart,run,problem,watch,summary,history,updates,worlds,steps,dt,q0,seed,rig,lengths,rewardScale};
  }
  launch(updates,watch,checkpoint){
    if(this.child||!this.task.lengths.includes(updates))throw Error('Unsupported training request');
    const {bavail,bsize}=statfsSync(this.output);
    if(bavail*bsize<(192+Math.ceil(updates/250)*6)*1024**2+(watch?updates*this.task.bytes:0))throw Error('Insufficient disk space for run');
    const base=mkdtempSync(join(this.output,'run-'));
    const folder=join(base,'learner');
    const {file,args,cwd}=this.task.command(folder,updates,watch,checkpoint?.file);
    this.warmStart=checkpoint?.name;
    const log=this.log=join(base,'train.log');
    this.start=performance.now();
    this.run++;
    this.reset(folder,updates,watch);
    this.phase='Starting';
    const fd=openSync(log,'wx');
    try{
      this.child=spawn(file,args,{cwd:cwd??base,stdio:['ignore',fd,fd],detached:process.platform!=='win32'});
    }finally{closeSync(fd);}
    console.log(this.task.id+' · '+base);
    this.child.once('error',err=>{this.problem=err.message;});
    this.child.once('close',code=>{
      const stopped=this.phase==='Stopping';
      this.child=null;
      if(stopped){this.phase='Stopped';return;}
      try{
        if(code!==0){
          const last=logTail(log).trim().split('\n').at(-1);
          throw Error(this.problem||last||'Training failed');
        }
        this.sync();
        if(watch&&this.history.length!==updates)throw Error('Incomplete training recording');
        this.summary=this.task.result(folder,updates);
        this.phase='Complete';
      }catch(err){
        this.phase='Failed';this.problem=err.message;
        if(this.task.detail&&existsSync(join(folder,this.task.detail))){
          const detail=logTail(join(folder,this.task.detail)).trim().split('\n').at(-1);
          if(detail)this.problem=detail;
        }
        const diagnostic=logTail(log)+(this.task.detail?logTail(join(folder,this.task.detail)):'');
        this.exhausted=/CUDA out of memory|CUDA_ERROR_OUT_OF_MEMORY|CUDA error code 2\b/i.test(diagnostic);
        console.error(this.problem);
      }
    });
  }
  stop(){
    if(!this.child)return false;
    this.phase='Stopping';
    stopGroup(this.child);
    return true;
  }
}
