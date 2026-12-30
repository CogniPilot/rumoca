// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {mkdtempSync,rmSync} from 'node:fs';
import {join} from 'node:path';
import {observeMemory} from './device.mjs';
import {Sizing,timing} from './schedule.mjs';
import {policies} from './policies.mjs';
import {Session} from './session.mjs';
import {taskFrom} from './tasks.mjs';

// Probes never mutate the selected policy, the last recording or its replay cursor.
export class Deployment {
  constructor(config,output,programs={}){
    this.config=config;
    this.output=output;
    this.programs=programs;
    this.current=new Session(taskFrom(config,programs),output);
    const {task}=this.current;
    this.policies=policies(task,output);
    this.counts=task.counts;
    const anchors=task.probes??this.counts;
    const {id,model,kind,method,engine,args,recordArgs,seed,steps,dt,probeUpdates,profileId}=task;
    this.planner=new Sizing({
      counts:this.counts,anchors,horizon:steps,reserveMiB:config.reserveMiB,scheduler:programs.scheduler,
      probe:(...options)=>this.measure(...options),
      folder:join(output,id,'profiles'),files:task.profileFiles,
      signature:kind==='native'&&!profileId?null:{id,model,kind,method,engine,args,recordArgs,seed,steps,dt,probeUpdates,profileId},
    });
    this.sizing=false;
  }
  get busy(){return this.sizing||this.starting||Boolean(this.current.child);}
  info(){
    const info=this.current.info();
    return this.sizing?{...info,phase:'Sizing'}:info;
  }
  status(){
    const state=this.current.status(),plan=this.planner.status();
    const status={...state,...plan,counts:this.counts,sizing:this.sizing,policyFormat:this.policies?.ext};
    if(this.starting)return {...status,phase:'Starting',stage:'Checking GPU memory'};
    if(!this.sizing)return {...status,review:this.review===true};
    const probe=this.probe?.status();
    return {...status,phase:this.planner.abort?'Stopping':'Sizing',
      stage:probe?.stage??this.planner.label,stageNumber:probe?.stageNumber,stageCount:probe?.stageCount,
      wall:(performance.now()-this.start)/1000,completed:probe?.completed??probe?.history.length??0,
      probeBudget:probe?.updates,probeWorlds:this.planner.count};
  }
  fresh(worlds,output=this.output){
    if(!this.counts.includes(worlds))throw Error('Unsupported world count');
    return new Session(taskFrom({...this.config,worlds,sample:null},this.programs),output);
  }
  async launch(updates,watch,worlds,automatic=false,id=null){
    if(id&&(!this.policies||!watch))throw Error('Choose a live run to load a checkpoint.');
    const checkpoint=id?this.policies.resolve(id):null;
    this.starting=true;
    try{
      const next=this.fresh(worlds);
      if(automatic)await this.planner.ready(worlds,watch);
      next.run=this.current.run;
      next.launch(updates,watch,checkpoint);
      this.review=false;
      this.current=next;
      this.planner.actual=null;
      if(automatic)next.child.once('close',()=>{
        this.planner.compare(worlds,next.summary).catch(error=>{
          this.planner.notice='Could not verify the run timing. '+error.message;
        });
      });
    }finally{this.starting=false;}
  }
  async measure(count,device,watch,validation){
    const scratch=mkdtempSync(join(this.current.output,'probe-'));
    try{
      const probe=this.probe=this.fresh(count,scratch);
      const task=probe.task;
      const updates=validation?task.validationUpdates:task.probeUpdates;
      task.lengths=[updates];
      probe.launch(updates,watch);
      const finish=observeMemory(probe.child,device);
      await new Promise(resolve=>probe.child.once('close',resolve));
      const bytes=await finish();
      if(this.planner.abort||probe.exhausted)return null;
      if(!probe.summary)throw Error(probe.problem||'Incomplete timing probe');
      return timing(count,task.steps,probe.summary,bytes);
    }finally{
      this.probe=null;
      rmSync(scratch,{recursive:true,force:true});
    }
  }
  async size(watch,force){
    this.sizing=true;
    this.start=performance.now();
    this.review=false;
    try{await this.planner.run(watch,force);this.review=!!this.planner.selected;}
    catch(error){this.planner.selected=null;this.planner.limit=error.message;}
    finally{this.sizing=false;}
  }
  stop(){
    if(!this.sizing)return this.current.stop();
    this.planner.abort=true;
    this.planner.selected=null;
    this.planner.limit='Sizing stopped.';
    this.probe?.stop();
    return true;
  }
}
