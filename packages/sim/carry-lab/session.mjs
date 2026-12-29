// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {existsSync, readFileSync, mkdirSync, mkdtempSync, openSync, closeSync} from 'node:fs';
import {join} from 'node:path';
import {checkpoints} from './checkpoints.mjs';
import {spawn,execFileSync} from 'node:child_process';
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

export function best(trials) {
  return trials.reduce((winner,trial)=>trial.rate>(winner?.rate??0)?trial:winner,null);
}

const candidates=[128,256,512,1024,1536,2048,2560,3072,3584,4096];
const updates=600;

function freeMiB() {
  try {
    const id=process.env.CUDA_VISIBLE_DEVICES?.split(',')[0]||'0';
    return Number(execFileSync('nvidia-smi',['--id='+id,'--query-gpu=memory.free','--format=csv,noheader,nounits'],
      {encoding:'utf8',timeout:2000,stdio:['ignore','pipe','ignore']}).trim());
  }catch{return NaN;}
}
const isAlive=pid=>{try{process.kill(pid,0);return true;}catch{return false;}};
const line=(...fields)=>fields.join('\t')+'\n';

export class Session {
  phase='idle';
  message='Choose Train to measure learner throughput.';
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
      } else this.message='Preview of a short training run · Choose Train to measure throughput.';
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

  status() {
    this.refresh();
    const preview=!!this.current && existsSync(join(this.current,'poses.bin'));
    const full=!!this.current&&existsSync(join(this.current,'clip.bin'));
    const history=this.phase==='replay'?metrics(this.selected.dir).filter(r=>r[0]<=this.selected.update):metrics(this.current);
    const row=history.at(-1);
    return line(this.phase,this.count,updates,Number(preview),this.message,this.generation,Number(full),this.selected?.id??'',this.recommended,this.sizingLimit,this.options.robot??"g1")
      +line(...(row??[]))+this.trials.map(t=>line(t.count,t.rate)).join('')
      +history.map(r=>line('reward',r[0],r[3],r[1])).join('');
  }

  async launch(dir,n,probe,preview=false) {
    const {physics,task,targets,fit,cublas,repo}=this.options;
    const log=dir+'.log';
    const args=['xtask','verify','cuda-carry-train',dir,'--physics',physics,'--task',task,
      '--targets',targets,'--fit',fit,'--cublas',cublas,'--worlds',String(n),
      '--batch',String(n*8),'--updates',String(preview?1:updates),'--preview-worlds',String(n)];
    if(this.options.robot==='agibot')args.push('--agibot');
    if(probe) args.push('--probe-updates','5');
    if(this.selected)args.push(preview?'--preview-checkpoint':'--initial-policy',this.selected.path);
    const fd=openSync(log,'wx');
    let child;
    try {
      child=spawn('cargo',args,{cwd:repo,detached:true,stdio:['ignore',fd,fd]});
      this.child=child;
    } finally {closeSync(fd);}
    try {
      const [code]=await once(child,'exit');
      if(this.phase==='stopping') return false;
      if(code===0) return true;
      const tail=readFileSync(log,'utf8').slice(-8192);
      if(probe && /CUDA error code 2\b|CUDA_ERROR_OUT_OF_MEMORY|CUDA out of memory/i.test(tail))return false;
      if(tail.includes('carry task is busy'))throw Error('Another carry task is active. Wait for it to finish and retry.');
      console.error(tail);
      throw Error('Learner failed · see '+log.split('/').pop());
    } finally {this.child=null;}
  }

  async measure() {
    this.trials=[];
    this.phase='sizing';
    this.recommended=0;
    this.sizingLimit='';
    const initial=freeMiB();
    this.generation++;
    mkdirSync(this.options.output,{recursive:true});
    this.root=mkdtempSync(join(this.options.output,'carry-'));
    for(const n of candidates) {
      this.count=n;
      this.current=join(this.root,'probe-'+n);
      this.message='Measuring '+n.toLocaleString('en-US')+' worlds';
      if(!await this.run(this.current,n,true)){
        if(this.phase==='stopping')return;
        if(freeMiB()<initial-768)throw Error('Free GPU memory dropped during sizing. Retry when the other job finishes.');
        this.sizingLimit=n.toLocaleString('en-US')+' worlds exceeded available GPU memory.';
        break;
      }
      const rows=metrics(this.current);
      if(rows.length!==5)throw Error('Incomplete throughput probe');
      this.trials.push({count:n,rate:throughput(rows)});
    }
    if(this.phase==='stopping')return;
    const selected=best(this.trials);
    if(!selected)throw Error('Insufficient free GPU memory. Free GPU memory and retry.');
    this.recommended=this.count=selected.count;
    this.current=join(this.root,'probe-'+this.count);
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

  async train() {
    this.count=this.recommended;
    this.phase='training';
    this.root=mkdtempSync(join(this.options.output,'carry-'));
    this.generation++;
    this.current=join(this.root,'training');
    this.message=this.selected?'Warm start · '+this.selected.label:'Training';
    if(!await this.run(this.current,this.count,false))return;
    if(metrics(this.current).at(-1)?.[0]!==updates || !existsSync(join(this.current,'ema.f32')))
      throw Error('Incomplete training output');
    this.phase='finished';
    this.message='Training complete';
  }

  stop() {
    if(!this.child?.pid)return false;
    this.phase='stopping';
    this.message='Stopping learner';
    try{process.kill(-this.child.pid,'SIGTERM');}catch(error){if(error.code!=='ESRCH')throw error;}
    return true;
  }

  action(name,id) {
    this.refresh();
    if(name==='stop')return this.stop();
    if(!['idle','finished','ready','error','replay'].includes(this.phase))return false;
    const selected=id?checkpoints(this.options).find(c=>c.id===id):null;
    if(id&&!selected)return false;
    if(name==='watch'&&!selected)return false;
    if(name==='go'&&(!this.recommended||!['replay','ready'].includes(this.phase)))return false;
    if(!['size','go','watch'].includes(name))return false;
    this.selected=selected;
    const job=name==='size'?this.measure():name==='watch'?this.watch():this.train();
    job.catch(error=>{
      console.error(error);
      this.phase='error';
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
