// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {existsSync, readFileSync, mkdirSync, mkdtempSync, openSync, closeSync} from 'node:fs';
import {join} from 'node:path';
import {checkpoints} from './checkpoints.mjs';
import {best,logTail} from '../training/progress.mjs';
import {spawn} from 'node:child_process';
import {observeMemory} from '../training/device.mjs';
import {timing} from '../training/schedule.mjs';
import {carrySizing,counts,horizon,lengths,probeUpdates} from './sizing.mjs';
import {once} from 'node:events';

export function metrics(dir) {
  if (!dir || !existsSync(join(dir,'updates.tsv'))) return [];
  const lines=readFileSync(join(dir,'updates.tsv'),'utf8').split('\n').slice(1,-1);
  return lines.map(line=>line.split('\t').map(Number)).filter(row=>
    row.length===8 && row.every(Number.isFinite) && row[1]>0 && row[2]>0);
}

// Exclude startup and one warmup update. Count all timed transitions, including
// terminated episodes, divided by total elapsed time (not mean of rates).
export function throughput(rows) {
  const timed=rows.slice(1);
  if (!timed.length) throw Error('Missing timed updates');
  return timed.reduce((s,r)=>s+r[1]*r[2],0)/timed.reduce((s,r)=>s+r[1],0);
}

export {best};

const candidates=[128,256,512,1024,1536,2048,2560,3072,3584,4096];
const updates=600;
const summary=rows=>({warm:throughput(rows),samples:rows.slice(1).map(r=>Math.round(r[1]*1e9))});

const isAlive=pid=>{try{process.kill(pid,0);return true;}catch{return false;}};
const line=(...fields)=>fields.join('\t')+'\n';

export class Session {
  phase='idle';
  record=true;
  updates=updates;
  message='Select Auto size worlds or choose a fixed world count.';
  trials=[];
  count=0;
  child=null;
  current=null;
  generation=0;
  selected=null;
  recommended=0;
  sizingLimit='';

  constructor(options,run) {
    this.options=options;
    this.run=run??((...args)=>this.launch(...args));
    if(options.sample){
      const pose=readFileSync(join(options.sample,'poses.bin'));
      this.count=pose.readUInt32LE(8);
      this.current=options.sample;
      const final=checkpoints(options).find(c=>c.dir===this.current&&c.update===updates);
      if(final&&metrics(this.current).at(-1)?.[0]===updates&&existsSync(join(this.current,'clip.bin'))){
        this.phase='replay';
        this.selected=final;
        this.message=final.label;
      } else this.message='Preview of a short training run. Choose Auto size worlds to measure throughput.';
    }
    if(options.sizing){
      for(const count of candidates){
        const dir=join(options.sizing,'probe-'+count);
        const rows=metrics(dir);
        if(rows.length!==5||rows.some(row=>Math.round(row[1]*row[2]/64)!==count))break;
        this.trials.push({count,rate:throughput(rows)});
      }
      if(!this.trials.length)throw Error('No complete sizing samples');
      this.recommended=best(this.trials).count;
    }
    if(options.attach) {
      this.current=options.attach;
      this.count=options.worlds;
      this.phase='attached';
      this.refresh();
    }
  }

  refresh() {
    if (this.phase!=='attached') return;
    const rows=metrics(this.current);
    if (rows.at(-1)?.[0]===updates && existsSync(join(this.current,'ema.f32'))) {
      this.phase='finished';
      this.message='Training complete';
    } else if (!isAlive(this.options.pid)) {
      this.phase='error';
      this.message='Attached process exited before completion';
    } else {
      this.message=existsSync(join(this.current,'poses.bin'))?'Training':'Metrics only · this run started before pose streaming';
    }
  }

  stage(){
    const last=this.child&&this.current?logTail(this.current+'.log').trim().split('\n').at(-1):'';
    if(last.includes('waiting for file lock'))return 'Waiting for the Rust build to finish';
    if(last.includes('Compiling '))return 'Building the trainer';
    return this.planner?.label??'Preparing learner';
  }

  plan() {
    const sizing=this.phase==='sizing';
    const data=this.planner?.status()??{planning:{watch:true},trials:this.trials,limit:this.sizingLimit};
    return {...data,counts,lengths,sizing,updates:this.updates,watch:this.record,policy:this.sizedPolicy??'',
      recommendation:this.recommended,probeWorlds:this.planner?.count,probeBudget:probeUpdates,
      wall:sizing?(performance.now()-this.started)/1000:0,stage:this.stage()};
  }

  status() {
    this.refresh();
    const preview=!!this.current && existsSync(join(this.current,'poses.bin'));
    const full=!!this.current&&existsSync(join(this.current,'clip.bin'));
    const history=this.phase==='replay'?metrics(this.selected.dir).filter(r=>r[0]<=this.selected.update):metrics(this.current);
    const row=history.at(-1);
    return line(this.phase,this.count,this.updates,Number(preview),this.message,this.generation,Number(full),this.selected?.id??'',this.recommended,this.sizingLimit,this.options.robot??"g1")
      +line(...(row??[]))+this.trials.map(t=>line(t.count,t.rate)).join('')
      +history.map(r=>line('reward',r[0],r[3],r[1])).join('');
  }

  async launch(dir,n,probe,preview=false) {
    const {physics,task,targets,fit,cublas,repo}=this.options;
    const log=dir+'.log';
    const xtask=process.env.RUMOCA_LAB_XTASK;
    const args=['verify','cuda-carry-train',dir,'--physics',physics,'--task',task,
      '--targets',targets,'--fit',fit,'--cublas',cublas,'--worlds',String(n),
      '--updates',String(preview?1:this.updates),'--preview-worlds',String(preview||this.record?n:0)];
    if(!xtask)args.unshift('xtask');
    if(process.env.RUMOCA_CARRY_TRAINER)args.push('--trainer',process.env.RUMOCA_CARRY_TRAINER);
    if(!preview)args.push('--study-schedule');
    if(this.options.robot==='agibot')args.push('--agibot');
    if(probe)args.push('--probe-updates',String(probeUpdates));
    if(this.selected)args.push(preview?'--preview-checkpoint':'--initial-policy',this.selected.path);
    const fd=openSync(log,'wx');
    let child;
    try {
      child=spawn(xtask??'cargo',args,{cwd:repo,detached:true,stdio:['ignore',fd,fd]});
      this.child=child;
    } finally {closeSync(fd);}
    const finish=probe?observeMemory(child,this.planner.device):null;
    try {
      const [code]=await once(child,'exit');
      if(this.phase==='stopping') return false;
      if(code===0) return true;
      const tail=readFileSync(log,'utf8').slice(-8192);
      if(probe && /CUDA error code 2\b|CUDA_ERROR_OUT_OF_MEMORY|CUDA out of memory/i.test(tail))return false;
      if(tail.includes('carry task is busy'))throw Error('Another carry task is active. Wait for it to finish and retry.');
      console.error(tail);
      throw Error('Learner failed · see '+log.split('/').pop());
    } finally {this.child=null;if(finish)this.peak=await finish();}
  }

  async probe(n,device,watch,validation){
    this.count=n;
    this.current=join(this.root,(validation?'check-':'probe-')+n);
    this.message=this.planner.label+' · '+n.toLocaleString('en-US')+' worlds';
    if(!await this.run(this.current,n,true))return null;
    const rows=metrics(this.current);
    if(rows.length!==probeUpdates||rows.some(r=>Math.round(r[1]*r[2])!==n*horizon))
      throw Error('Incomplete throughput probe');
    return timing(n,horizon,summary(rows),this.peak);
  }

  async measure(force) {
    this.phase='sizing';
    this.started=performance.now();
    this.recommended=0;
    this.sizingLimit='';
    this.generation++;
    this.count=0;
    this.current=null;
    this.message='Checking available GPU memory';
    mkdirSync(this.options.output,{recursive:true});
    this.root=mkdtempSync(join(this.options.output,'carry-'));
    this.planner=carrySizing(this.options,this.selected,this.updates,(...args)=>this.probe(...args));
    this.sizedPolicy=this.selected?.id??'';
    this.sizedUpdates=this.updates;
    const run=this.planner.run(this.record,force);
    this.trials=this.planner.trials;
    await run;
    if(this.phase==='stopping')return;
    const result=this.planner.selected;
    this.recommended=this.count=result.count;
    this.current=join(this.root,(this.planner.chosen?'check-':'probe-')+this.count);
    this.sizingLimit=this.planner.limit;
    this.phase='ready';
    this.message='Best measured throughput';
  }

  async watch() {
    this.generation++;
    this.phase='loading';
    this.message='Running checkpoint from the start of the clip…';
    this.count=16;
    const {dir,update}=this.selected;
    this.current=null;
    if(update===updates && existsSync(join(dir,'clip.bin'))&&existsSync(join(dir,'poses.bin'))) {
      this.current=dir;
    } else {
      mkdirSync(this.options.output,{recursive:true});
      const dest=join(mkdtempSync(join(this.options.output,'watch-')),'preview');
      if(!await this.run(dest,16,false,true))return;
      this.current=dest;
    }
    this.message=this.selected.label;
    this.phase='replay';
  }

  async train(count,automatic) {
    this.phase='training';
    if(automatic&&this.planner){
      this.message='Checking available GPU memory';
      await this.planner.ready(count,this.record);
      if(this.phase==='stopping')return;
    }
    this.count=count;
    mkdirSync(this.options.output,{recursive:true});
    this.root=mkdtempSync(join(this.options.output,'carry-'));
    this.generation++;
    this.current=join(this.root,'training');
    this.message=this.selected?'Warm start · '+this.selected.label:'Training';
    if(!await this.run(this.current,this.count,false))return;
    const rows=metrics(this.current);
    if(rows.at(-1)?.[0]!==this.updates||!existsSync(join(this.current,'ema.f32')))
      throw Error('Incomplete training output');
    if(automatic&&this.planner){
      try{await this.planner.compare(count,summary(rows));}
      catch(error){this.planner.notice='Could not verify the run timing. '+error.message;}
    }
    this.phase='finished';
    this.message='Training complete';
  }

  stop() {
    if(!['training','sizing','loading'].includes(this.phase))return false;
    if(this.phase==='sizing'&&this.planner)this.planner.abort=true;
    this.phase='stopping';
    if(!this.child?.pid)return true;
    this.message='Stopping learner';
    try{process.kill(-this.child.pid,'SIGTERM');}catch(error){if(error.code!=='ESRCH')throw error;}
    return true;
  }

  busy() {
    this.refresh();
    return !['idle','finished','ready','error','replay'].includes(this.phase);
  }

  action(name,id,{worlds,watch=true,refresh=false,length=updates}={}) {
    if(name==='stop')return this.stop();
    if(this.busy())return false;
    const selected=id?checkpoints(this.options).find(c=>c.id===id):null;
    if(id&&!selected)return false;
    if(name==='watch'&&!selected)return false;
    if(!['size','go','watch'].includes(name)||!lengths.includes(length))return false;
    const automatic=worlds===undefined;
    if(!automatic&&!counts.includes(worlds))return false;
    if(name==='go'&&automatic){
      if(!this.recommended||!['replay','ready','finished'].includes(this.phase))return false;
      if(this.planner&&(this.sizedUpdates!==length||watch!==this.planner.watch||this.sizedPolicy!==(id||'')))return false;
    }
    this.selected=selected;
    if(name!=='watch'){
      this.record=watch;
      this.updates=length;
      if(!automatic){this.recommended=0;this.planner=null;this.trials=[];this.sizingLimit='';}
    }
    const job=name==='size'?this.measure(refresh):name==='watch'?this.watch():this.train(worlds??this.recommended,automatic);
    job.catch(error=>{
      console.error(error);
      this.phase='error';this.recommended=0;
      this.message=error.message.replace(/[\t\r\n]/g,' ');
    }).finally(()=>{
      if(this.phase==='stopping'){
        this.phase='idle';this.recommended=0;
        this.message='Stopped';
      }
    });
    return true;
  }
}
