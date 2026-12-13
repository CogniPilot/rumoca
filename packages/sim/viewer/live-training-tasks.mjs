import {gullTask,mantaTask,sharkTask,whaleTask} from './wildlife-training-tasks.mjs';
import {basinTask,droneTask,droneAcroTask,motorboatTask,submarineTask,whalerTask} from './vehicle-training-tasks.mjs';
import {sailTrainingTasks} from './sail-training-tasks.mjs';
import {diverTask} from './diver-training.mjs';
import {microduckTask} from './microduck-training.mjs';
import {vehicleCatalog} from './vehicle-catalog.mjs';

export function trainingPolicyShape(task){
  return task.policyShape??[task.actionNames.length,task.featureNames.length];
}
const tasksById=new Map();
for(const task of [sharkTask,gullTask,mantaTask,whaleTask,...sailTrainingTasks,submarineTask,droneTask,droneAcroTask,
  motorboatTask,whalerTask,basinTask,microduckTask,diverTask]){
  if(tasksById.has(task.id))throw Error('Duplicate training model '+task.id);
  if(!task.id||!task.plant||trainingPolicyShape(task).length!==2||
    !trainingPolicyShape(task).every(size=>Number.isSafeInteger(size)&&size>0))
    throw Error('Invalid training model '+task.id);
  if(!task.createRollout&&(!(task.dt>0)||!Number.isSafeInteger(task.ticksPerDecision)||task.ticksPerDecision<1||
    !task.outputs?.length||['scenario','observe','act','reward','pose'].some(name=>typeof task[name]!=='function')))
    throw Error('Incomplete training rollout for '+task.id);
  tasksById.set(task.id,Object.freeze(task));
}
for(const vehicle of Object.values(vehicleCatalog)){
  if(vehicle.trainingTask&&!tasksById.has(vehicle.trainingTask))
    throw Error('Unknown training model '+vehicle.trainingTask+' for '+vehicle.id);
}
export const trainingTasks=Object.freeze([...tasksById.values()]);
export function getTrainingTask(id){
  const task=tasksById.get(id);
  if(!task)throw Error('Unknown training task '+id);
  return task;
}
export function validateWeights(task,weights){
  const [rows,cols]=trainingPolicyShape(task);
  if(!Array.isArray(weights)||weights.length!==rows||!Array.from(weights).every(row=>
    Array.isArray(row)&&row.length===cols&&Array.from(row).every(Number.isFinite))){
    throw Error(task.label+' requires a finite '+rows+' × '+cols+' policy matrix.');
  }
  return weights;
}
export function validateTrainingCheckpoint(task,checkpoint){
  if(checkpoint?.version!==1||checkpoint.task!==task.id||!Number.isFinite(checkpoint.score)||
     !Number.isSafeInteger(checkpoint.bestRound)||checkpoint.bestRound<0)throw Error('Invalid '+task.label+' checkpoint.');
  validateWeights(task,checkpoint.weights);
  if(checkpoint.flightMode!==undefined&&checkpoint.flightMode!==task.flightMode)
    throw Error('Invalid flight mode for '+task.label+' checkpoint.');
  return task.flightMode===undefined?checkpoint:{...checkpoint,flightMode:task.flightMode};
}

const prefix='ocean.live-training.applied.v1.';
const savedPrefix='ocean.live-training.saved.v1.';
const applied=new Map();
const sessionPolicies=new Map();

function parseCheckpoint(id,raw){
  const round=raw?.bestRound??raw?.round;
  const score=raw?.score??raw?.validationReward??raw?.validation?.trained??raw?.validation?.score;
  const weights=id==='shark'&&raw?.weights?.every?.(Number.isFinite)?raw.weights.map(value=>[value]):raw?.weights;
  const checkpoint={task:raw?.task??id,version:raw?.version??1,bestRound:round,score,weights};
  if(raw?.flightMode!==undefined)checkpoint.flightMode=raw.flightMode;
  return validateTrainingCheckpoint(getTrainingTask(id),checkpoint);
}
export function importTrainingCheckpoint(raw,selected){
  const id=raw?.task??(raw?.flightMode===2?'drone-acro':raw?.flightMode===0?'drone':
    Array.isArray(raw?.weights)&&raw.weights.length===8&&raw.weights[0]?.length===15?'diver':selected);
  return parseCheckpoint(id,raw);
}
export function savedTrainingPolicies(task){
  const keyPrefix=savedPrefix+task+'.',entries=new Map();
  try{
    for(let i=0;i<globalThis.localStorage.length;i++){
      const key=globalThis.localStorage.key(i);
      if(!key?.startsWith(keyPrefix))continue;
      try{
        const value=JSON.parse(globalThis.localStorage.getItem(key));
        const id=key.slice(keyPrefix.length);
        if(typeof value.name!=='string'||!Number.isFinite(value.updated))continue;
        entries.set(id,{id,name:value.name,updated:value.updated,checkpoint:parseCheckpoint(task,value.checkpoint)});
      }catch{}
    }
  }catch{}
  for(const [key,value] of sessionPolicies)if(key.startsWith(keyPrefix))entries.set(value.id,value);
  return [...entries.values()].sort((a,b)=>b.updated-a.updated||a.name.localeCompare(b.name));
}
export function rememberTrainingPolicy(task,raw,name,id){
  const checkpoint=parseCheckpoint(task,raw),weights=JSON.stringify(checkpoint.weights);
  if(id===undefined){
    const existing=savedTrainingPolicies(task).find(entry=>JSON.stringify(entry.checkpoint.weights)===weights);
    if(existing)return existing;
  }
  id??=Array.from(crypto.getRandomValues(new Uint8Array(12)),v=>v.toString(16).padStart(2,'0')).join('');
  const entry={id,name:String(name).trim().slice(0,80)||'Policy',checkpoint,updated:Date.now()};
  const key=savedPrefix+task+'.'+id;
  try{globalThis.localStorage.setItem(key,JSON.stringify(entry));sessionPolicies.delete(key);}
  catch{sessionPolicies.set(key,entry);}
  return entry;
}
globalThis.addEventListener?.('storage',event=>{
  if(!event.key)applied.clear();
  else if(event.key.startsWith(prefix))applied.delete(event.key.slice(prefix.length));
});
function readAppliedPolicy(id){
  if(!applied.has(id)){
    let checkpoint=null;
    try{
      const value=globalThis.localStorage?.getItem(prefix+id);
      if(value){
        const raw=JSON.parse(value);
        const task=id==='drone'&&raw.task==='drone-acro'?'drone-acro':id;
        checkpoint=parseCheckpoint(task,raw);
      }
    }catch{}
    applied.set(id,checkpoint);
  }
  return applied.get(id);
}
export const getAppliedDronePolicy=()=>readAppliedPolicy('drone');
export function getAppliedPolicy(id){
  const checkpoint=readAppliedPolicy(id==='drone-acro'?'drone':id);
  return checkpoint?.task===id?checkpoint:null;
}
export function setAppliedPolicy(id,checkpoint){
  if(checkpoint)checkpoint=parseCheckpoint(id,checkpoint);
  else if(id==='drone'||id==='drone-acro'){
    if(!getAppliedPolicy(id))return;
  }
  if(id==='drone-acro')id='drone';
  try{
    if(checkpoint)globalThis.localStorage.setItem(prefix+id,JSON.stringify(checkpoint));
    else globalThis.localStorage.removeItem(prefix+id);
  }catch{}
  applied.set(id,checkpoint??null);
}
