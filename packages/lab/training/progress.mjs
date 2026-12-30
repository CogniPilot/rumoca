// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {closeSync,existsSync,fstatSync,openSync,readSync} from 'node:fs';

// Read a bounded tail from the learner's existing log. Sampling progress must
// never force a CUDA synchronization in the training loop.
export function logTail(file){
  if(!file||!existsSync(file))return '';
  const fd=openSync(file,'r');
  try{
    const length=fstatSync(fd).size,buffer=Buffer.alloc(Math.min(length,16384));
    return buffer.subarray(0,readSync(fd,buffer,0,buffer.length,length-buffer.length)).toString('utf8');
  }finally{closeSync(fd);}
}

const pollenStages=[
  ['Loading PyTorch','Loading PyTorch'],
  ['Loading MJLab','Loading MJLab and the Pollen task registry'],
  ['Configuring the training device','Checking CUDA and the training task'],
  ['Building training worlds','Building training worlds'],
  ['Warp 1.','Initializing MuJoCo Warp'],
  ['Module mujoco_warp','Preparing physics kernels'],
  ['Environment seed','Initializing environments'],
  ['Storing git diff','Collecting the first rollout'],
];
export function progress(log,detail){
  if(detail!==undefined){
    const update=Array.from(detail.matchAll(/Learning iteration\s+(\d+)\s*\//g)).at(-1);
    if(update)return {stage:'Updating PPO',completed:Number(update[1])+1};
    const marker=Array.from(detail.matchAll(/^\[Lab setup (\d+)\] ([^\n\r]+)/gm)).at(-1);
    if(marker)return {stage:marker[2],stageNumber:Number(marker[1])+1,stageCount:Math.max(16,Number(marker[1])+1)};
    const index=pollenStages.findLastIndex(([marker])=>detail.includes(marker));
    if(index>=0)return {stage:pollenStages[index][1],stageNumber:index+2,stageCount:pollenStages.length+2};
    return {stage:log?'Loading Pollen trainer':'Checking the Pollen source revision',stageNumber:1,stageCount:pollenStages.length+2};
  }
  const update=Array.from(log.matchAll(/^update (\d+) reward /gm)).at(-1);
  return update?{stage:'Updating policy',completed:Number(update[1])}:{stage:'Loading training model'};
}

export function rateAfterWarmup(steps,seconds,updates,first){
  if(!(first>0&&first<seconds&&updates>1))return null;
  return steps*(updates-1)/(seconds-first);
}

export function best(trials){
  return trials.reduce((winner,trial)=>trial.rate>(winner?.rate??0)?trial:winner,null);
}
