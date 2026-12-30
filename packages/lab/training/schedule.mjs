// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {execFile} from 'node:child_process';
import {createHash} from 'node:crypto';
import {createReadStream,existsSync,mkdirSync,readFileSync,renameSync,writeFileSync} from 'node:fs';
import {join} from 'node:path';
import {gpu} from './device.mjs';
import {best} from './progress.mjs';

const positive=n=>Number.isSafeInteger(n)&&n>0;
const mib=1024**2;

// Only the local host can choose a program. No inference or timing data pass
// through the browser on the training path.
export function schedule(input,file='rumoca-lab'){
  return new Promise((resolve,reject)=>{
    const child=execFile(file,['training-schedule'],{timeout:15000},(error,out,err)=>{
      if(error?.code==='ENOENT')return reject(error);
      if(error)return reject(Error(err?.trim()||error.message));
      try{resolve(JSON.parse(out));}catch{reject(Error('Invalid Lab schedule report'));}
    });
    child.stdin.on('error',error=>{if(error.code!=='EPIPE')reject(error);});
    child.stdin.end(JSON.stringify(input));
  });
}

async function identity(key,files){
  const hash=createHash('sha256').update(JSON.stringify(key));
  for(const file of files){
    const content=createHash('sha256');
    for await(const block of createReadStream(file))content.update(block);
    hash.update(content.digest());
  }
  return hash.digest('hex');
}

function valid(row,anchors){
  return anchors.includes(row.count)&&positive(row.bytes)&&positive(row.nanos);
}

function checkedCandidates(report,{trials,counts,budget,horizon}){
  const {selected,candidates}=report;
  const measured=new Map(trials.map(r=>[r.count,r]));
  const inside=(row,i)=>valid(row,counts)&&row.bytes<=budget&&
    row.count>=trials[0].count&&row.count<=trials.at(-1).count&&
    row.count>(candidates[i-1]?.count??0)&&row.measured===measured.has(row.count)&&
    (!row.measured||measured.get(row.count).nanos===row.nanos&&measured.get(row.count).bytes===row.bytes)&&
    Number.isFinite(row.rate)&&row.rate>0&&Math.abs(row.rate*row.nanos/(row.count*horizon*1e9)-1)<1e-9;
  if(!Array.isArray(candidates)||!candidates.every(inside)||
    !candidates.some(row=>['count','rate','nanos','bytes','measured'].every(k=>row[k]===selected[k])))
    throw Error('Invalid training schedule. Check the installed Rumoca Lab hardware CLI.');
  return candidates;
}

// Compare like-for-like work, since an update covers a different number
// of worlds on each candidate. Report overlap without treating adjacent
// updates in one run as independent statistical replicates.
function ranking(first,selected){
  if(!first||first===selected||first.samples.length<5||selected.samples.length<5)return null;
  const lower=Math.min(...first.samples)/first.count;
  const upper=Math.max(...selected.samples)/selected.count;
  return lower>upper?'reversed':'overlap';
}

function read(file,anchors){
  if(!file||!existsSync(file))return [];
  try{
    const rows=JSON.parse(readFileSync(file,'utf8'));
    if(Array.isArray(rows)&&rows.length&&rows.every((r,i)=>valid(r,anchors)&&r.count===anchors[i]&&Object.keys(r).length===3))return rows;
  }catch{ /* A partial or obsolete calibration is never used for a prediction. */ }
  return [];
}

function store(file,rows){
  if(!file)return;
  const temp=file+'.'+process.pid+'.tmp';
  writeFileSync(temp,JSON.stringify(rows));
  renameSync(temp,file);
}

export function timing(count,horizon,summary,bytes){
  if(!Number.isFinite(summary?.warm)||summary.warm<=0)throw Error('No complete update timing after warm-up');
  const nanos=Math.round(1e9*count*horizon/summary.warm);
  if(!positive(nanos))throw Error('Invalid warmed update time');
  return {count,rate:summary.warm,nanos,bytes,samples:summary.samples??[]};
}

// Measurements from a single activation may only be reused for the same
// device, graph, trainer, output mode and timing boundary.
export class Sizing {
  constructor({counts,anchors,horizon,probe,folder,signature,files=[],reserveMiB=1024,hardware=gpu,scheduler,
    estimate=input=>schedule(input,scheduler)}){
    if(!positive(horizon)||!positive(reserveMiB)||!Array.isArray(counts)||!Array.isArray(anchors)||!anchors.length||
      counts.some((n,i)=>!positive(n)||n<=(counts[i-1]??0))||
      anchors.some((n,i)=>!counts.includes(n)||n<=(anchors[i-1]??0)))throw Error('Invalid sizing domain');
    Object.assign(this,{counts,anchors,horizon,probe,folder,signature,files,reserveMiB,hardware,estimate});
    this.trials=[];
    this.limit='';
  }
  status(){
    const {trials,limit,check,forecast,method,fitError,notice,device,watch,step,steps,label,count,selected,loaded}=this;
    return {trials,limit,recommendation:selected?.count,planning:{forecast,check,method,fitError,notice,
      device:device?.name,watch,step,steps,label,count,loaded,actual:this.actual,chosen:this.chosen}};
  }
  async run(watch,force=false){
    this.abort=false;
    this.watch=watch;
    this.trials=[];
    this.selected=this.forecast=this.check=this.method=this.fitError=this.file=null;
    this.actual=this.chosen=this.maximum=null;
    this.budget=Infinity;
    this.loaded=false;
    this.limit=this.notice='';
    this.label='Checking available GPU memory';
    this.step=0;this.steps=0;this.count=null;
    this.device=await this.hardware();
    if(this.device){
      this.budget=this.device.freeBytes-this.reserveMiB*mib;
      if(this.budget<=0)throw Error('Insufficient free GPU memory after the configured reserve.');
      if(this.signature&&this.folder){
        mkdirSync(this.folder,{recursive:true});
        const key=['lab-update-v1',this.device.id,this.horizon,watch,this.counts,this.anchors,this.signature];
        const id=await identity(key,this.files);
        this.file=join(this.folder,id+'.json');
      }
    }else this.notice='GPU identity unavailable. Using measured throughput only.';
    let rows=force?[]:read(this.file,this.anchors);
    this.loaded=rows.length>0;
    if(this.loaded&&rows.length<this.anchors.length){
      this.limit='Profile covers up to '+rows.at(-1).count.toLocaleString('en-US')+' worlds. Recalibrate if more GPU memory is available.';
    }
    if(!this.loaded)rows=await this.calibrate();
    if(this.abort)return;
    if(!rows.length)throw Error(this.limit||'No completed training probes.');
    if(!this.device||!rows.every(r=>valid(r,this.anchors))){
      this.notice||='GPU memory counters unavailable. Using measured throughput only.';
      this.selected=best(this.trials);
      return;
    }
    if(!this.loaded)store(this.file,rows);
    try{await this.validate(rows);}
    catch(error){
      if(error.code!=='ENOENT'||this.forecast)throw error;
      this.notice='Install the Rumoca Lab hardware CLI for predictions. Showing measured rates.';
      if(this.loaded)await this.calibrate();
      this.selected=this.abort?null:best(this.trials);
      if(!this.abort&&!this.selected)throw Error(this.limit||'No completed training probes.');
    }
  }
  async measure(count,validation){
    if(this.abort)return;
    this.count=count;
    this.step++;
    const row=await this.probe(count,this.device,this.watch,validation);
    if(row&&(row.count!==count||!positive(row.nanos)||!Number.isFinite(row.rate)||row.rate<=0))
      throw Error('Timing probe disagrees with the requested batch');
    if(this.abort)return;
    if(!row||this.device&&row.bytes>this.budget){
      this.maximum=count-1;
      this.limit=count.toLocaleString('en-US')+' worlds exceeded the GPU memory budget.';
      return;
    }
    const {nanos,rate,bytes}=row;
    this.trials.push({count,nanos,rate,bytes,validation});
    return row;
  }
  async calibrate(){
    this.label='Calibrating training time';
    this.steps=this.anchors.length;
    const rows=[];
    for(const count of this.anchors){
      // A conservative per-world estimate can stop a ramp before a large
      // allocation. It never admits a deployment or prices unseen timings.
      const last=rows.at(-1);
      if(this.device&&rows.length>=2&&last.bytes>0&&count>this.budget/last.bytes*last.count){
        this.limit='Stopped before '+count.toLocaleString('en-US')+' worlds to keep the GPU memory reserve.';
        break;
      }
      const row=await this.measure(count,false);
      if(!row)break;
      rows.push({count,nanos:row.nanos,bytes:row.bytes});
    }
    return rows;
  }
  async validate(trials){
    const {counts,horizon,budget}=this;
    this.label='Predicting throughput';
    const request={action:'plan',counts,horizon,budget,trials};
    const report=await this.estimate(request);
    if(this.abort)return;
    const winner=this.forecast=report.selected;
    this.method=report.method;
    this.fitError=report.error_percent;
    if(!winner)throw Error('No calibrated count fits available memory. Recalibrate with fewer worlds.');
    this.label='Validating prediction';
    const candidates=checkedCandidates(report,request);
    const i=candidates.findIndex(row=>row.count===winner.count);
    const anchor=best(candidates.filter(row=>row.measured));
    const choices=[...new Set([winner,candidates[i-1],candidates[i+1],anchor].filter(Boolean).map(row=>row.count))];
    this.step=0;this.steps=choices.length;
    const results=[];
    for(const count of choices){
      if(this.maximum!=null&&count>this.maximum)continue;
      const row=await this.measure(count,true);
      if(this.abort)return;
      if(!row)continue;
      results.push(row);
      if(count===winner.count){
        const test=await this.estimate({action:'check',predicted:winner.nanos,samples:row.samples});
        if(this.abort)return;
        this.check={nanos:row.nanos,rate:row.rate,samples:row.samples.length,drift:test?.warn??null,
          error:100*(row.nanos/winner.nanos-1)};
      }
    }
    if(this.abort)return;
    if(!results.length)throw Error('No validation run fit. Recalibrate with fewer worlds.');
    this.selected=best(results);
    this.chosen=candidates.find(row=>row.count===this.selected.count);
    if(this.check){
      this.check.regret=100*(this.selected.rate/this.check.rate-1);
      this.check.ranking=ranking(results.find(row=>row.count===winner.count),this.selected);
    }
    if(!this.check||this.check.drift)this.notice='Prediction missed. Check other GPU jobs and recalibrate before relying on this profile.';
    else if(this.check.drift===null)this.notice='Too few timing samples to assess calibration drift.';
    else if(this.check.ranking==='reversed')this.notice='Another batch was faster across all checked updates. Recalibrate on an idle GPU.';
    else if(this.check.ranking==='overlap')this.notice='Update timings overlap. The fastest count may change between runs.';
    this.label='Validated throughput';
    this.count=this.selected.count;
  }
  // Free memory can change while the user reviews the recommendation.
  async ready(count,watch){
    const selected=this.selected;
    if(!selected||count!==selected.count||watch!==this.watch)throw Error('Size this run before starting it.');
    if(!this.device)return;
    const device=await this.hardware();
    const required=Math.max(selected.bytes??0,this.chosen?.bytes??0)+this.reserveMiB*mib;
    if(device?.id===this.device.id&&device.freeBytes>=required)return;
    this.selected=null;
    this.notice='GPU or available memory changed. Run auto size again.';
    throw Error(this.notice);
  }
  async compare(count,summary){
    const forecast=this.chosen;
    if(!forecast||forecast.count!==count||!summary?.warm)return;
    const row=timing(count,this.horizon,summary);
    const request={action:'check',predicted:forecast.nanos,samples:row.samples};
    const test=await this.estimate(request);
    if(this.chosen!==forecast)return;
    this.actual={count,nanos:row.nanos,rate:row.rate,samples:row.samples.length,drift:test?.warn??null,
      error:100*(row.nanos/forecast.nanos-1)};
    if(test?.warn)this.notice='Training time has drifted. Check competing GPU work and recalibrate.';
  }
}
