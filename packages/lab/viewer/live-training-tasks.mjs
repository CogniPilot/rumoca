import {gullTask,mantaTask,sharkTask,swimmerTasks} from './wildlife-training-tasks.mjs';
import {basinTask,droneTask,droneAcroTask,motorboatTask,submarineTask,whalerTask} from './vehicle-training-tasks.mjs';
import {sailTrainingTasks} from './sail-training-tasks.mjs';
import {diverTask} from './diver-training.mjs';
import {f16Task} from './f16-training.mjs';
import {microduckTask} from './microduck-training.mjs';
import vehicleSpecs from './generated/fleet.json' with {type:'json'};

import {trainingPolicyShape,decodePolicy,appliedPolicy,storePolicy,checkpointTask,
  policyOwner,policySlot,policyForTask} from './policy-checkpoints.mjs';
export {trainingPolicyShape,validateTrainingCheckpoint,validateWeights} from './policy-checkpoints.mjs';

const tasksById=new Map();
for(const task of [sharkTask,gullTask,mantaTask,...swimmerTasks,...sailTrainingTasks,submarineTask,droneTask,droneAcroTask,
  motorboatTask,whalerTask,basinTask,microduckTask,f16Task,diverTask]){
  if(tasksById.has(task.id))throw Error('Duplicate training model '+task.id);
  if(!task.id||!task.plant||trainingPolicyShape(task).length!==2||
    !trainingPolicyShape(task).every(size=>Number.isSafeInteger(size)&&size>0))
    throw Error('Invalid training model '+task.id);
  if(!task.createRollout&&(!(task.dt>0)||!Number.isSafeInteger(task.ticksPerDecision)||task.ticksPerDecision<1||
    !task.outputs?.length||['scenario','observe','act','reward','pose'].some(name=>typeof task[name]!=='function')))
    throw Error('Incomplete training rollout for '+task.id);
  tasksById.set(task.id,Object.freeze(task));
}
for(const vehicle of vehicleSpecs){
  if(vehicle.trainingTask&&!tasksById.has(vehicle.trainingTask))
    throw Error('Unknown training model '+vehicle.trainingTask+' for '+vehicle.id);
}
export const trainingTasks=Object.freeze([...tasksById.values()]);
export function getTrainingTask(id){
  const task=tasksById.get(id);
  if(!task)throw Error('Unknown training task '+id);
  return task;
}

const savedPrefix='ocean.live-training.saved.v1.';
const sessionPolicies=new Map();


const parseCheckpoint=(id,raw)=>decodePolicy(getTrainingTask(id),raw);
export function importTrainingCheckpoint(raw,selected){
  const task=checkpointTask(trainingTasks,raw,selected)??getTrainingTask(raw?.task??selected);
  return decodePolicy(task,raw);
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
export const getAppliedDronePolicy=()=>appliedPolicy(policySlot(droneTask),trainingTasks);
export function getAppliedPolicy(id){
  const task=tasksById.get(id);
  return task?policyForTask(task,trainingTasks):null;
}
export function setAppliedPolicy(id,checkpoint){
  const task=getTrainingTask(id);
  if(checkpoint)checkpoint=parseCheckpoint(id,checkpoint);
  else if(!policyOwner(task,getAppliedPolicy(id)).canClear)return;
  storePolicy(policySlot(task),checkpoint);
}
