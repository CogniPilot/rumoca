import {PolicyCandidate,PolicyOwner,PolicyRecord} from './gui-launcher.mjs';

// A player can load a policy using its task's own schema without loading the training plants.
export function trainingPolicyShape(task){
  return task.policyShape??[task.actions??task.actionNames.length,task.features??task.featureNames.length];
}

export function validateWeights(task,weights){
  if(!policyCandidate(task,{weights}).matchesShape||!Array.from(weights).every(row=>
    Array.isArray(row)&&row.length===weights[0].length&&Array.from(row).every(Number.isFinite))){
    const [rows,cols]=trainingPolicyShape(task);
    throw Error(task.label+' requires a finite '+rows+' × '+cols+' policy matrix.');
  }
  return weights;
}

// The catalog supplies the same policy to the session and training hosts.
// Give the trainer its own rows so that it can update them in place.
export async function controllerWeights(task,pilot){
  const matches=p=>p.entity===task.entity&&p.id===task.pilot;
  if(!pilot){
    const response=await fetch(new URL('../library/catalog.json',import.meta.url));
    if(!response.ok)throw Error('Cannot load the policy for '+task.label);
    const world=(await response.json()).find(w=>(w.environment??w.model)===task.world);
    pilot=world?.traffic?.find(matches);
  }else if(!matches(pilot)){
    throw Error('Invalid controller source for '+task.label+'.');
  }
  const weights=pilot?.controllers?.find(c=>c.value===task.controller)?.weights;
  return validateWeights(task,weights).map(row=>[...row]);
}

export async function selectedControllerWeights(task,pilot){
  const checkpoint=policyForTask(task);
  const weights=checkpoint?validateWeights(task,checkpoint.weights):await controllerWeights(task,pilot);
  return weights.flat();
}

function checked(task,checkpoint,legacy){
  const record=PolicyRecord({
    sourceVersion:Number.isFinite(checkpoint?.version)?checkpoint.version:-1,
    legacy:+legacy,sameTask:+(checkpoint?.task===task.id),
    bestRound:Number.isSafeInteger(checkpoint?.bestRound)?checkpoint.bestRound:-1,
    finiteScore:+Number.isFinite(checkpoint?.score),
    modeReported:+(checkpoint?.flightMode!==undefined),sameMode:+(checkpoint?.flightMode===task.flightMode),
  });
  if(!record.accepted)throw Error('Invalid '+task.label+' checkpoint.');
  validateWeights(task,checkpoint.weights);
  if(!record.compatible)throw Error('Invalid flight mode for '+task.label+' checkpoint.');
  const data=legacy?{...checkpoint,version:record.version}:checkpoint;
  return task.flightMode===undefined?data:{...data,flightMode:task.flightMode};
}

export function validateTrainingCheckpoint(task,checkpoint){
  return checked(task,checkpoint,false);
}

function policyCandidate(task,raw,selected){
  const [rows,columns]=trainingPolicyShape(task);
  const weights=Array.isArray(raw?.weights)?raw.weights:[];
  return PolicyCandidate({
    rows,columns,selected:+(task.id===selected),hasSignature:+!!task.policyShape,
    named:+(raw?.task!=null),sameTask:+(raw?.task===task.id),
    modeReported:+(raw?.flightMode!==undefined),matchesMode:+(task.flightMode===raw?.flightMode),
    sourceRows:weights.length,sourceColumns:weights[0]?.length??0,
    vector:+(typeof weights[0]==='number'&&weights.every(Number.isFinite)),
  });
}

export function checkpointTask(tasks,raw,selected){
  let choice,best=0;
  for(const task of tasks){
    const {priority}=policyCandidate(task,raw,selected);
    if(priority>best){choice=task;best=priority;}
  }
  return choice;
}

export function policyOwner(task,checkpoint){
  return PolicyOwner({hasMode:+(task.flightMode!==undefined),hasView:+(task.viewId!=null),
    stored:+!!checkpoint,named:+(checkpoint?.task!=null),sameTask:+(checkpoint?.task===task.id)});
}

export const policySlot=task=>policyOwner(task).useView?task.viewId:task.id;

const prefix='ocean.live-training.applied.v1.';
const applied=new Map();

export function decodePolicy(task,raw){
  const {id}=task;
  const round=raw?.bestRound??raw?.round;
  const score=raw?.score??raw?.validationReward??raw?.validation?.trained??raw?.validation?.score;
  const matrix=raw?.weights;
  const weights=policyCandidate(task,raw).asColumn?matrix.map(value=>[value]):matrix;
  const checkpoint={task:raw?.task??id,version:raw?.version,bestRound:round,score,weights};
  if(raw?.flightMode!==undefined)checkpoint.flightMode=raw.flightMode;
  return checked(task,checkpoint,raw?.version==null);
}

globalThis.addEventListener?.('storage',event=>{
  if(!event.key)applied.clear();
  else if(event.key.startsWith(prefix))applied.delete(event.key.slice(prefix.length));
});
export function appliedPolicy(id,tasks){
  if(!applied.has(id)){
    let checkpoint=null;
    try{
      const value=globalThis.localStorage?.getItem(prefix+id);
      if(value){
        const raw=JSON.parse(value);
        const task=checkpointTask(tasks,raw,id);
        // A player may know only one of several controllers sharing this slot.
        if(!task)return null;
        if(policySlot(task)!==id)return null;
        checkpoint=decodePolicy(task,raw);
      }
    }catch{}
    applied.set(id,checkpoint);
  }
  return applied.get(id);
}

export function policyForTask(task,tasks=[task]){
  const checkpoint=appliedPolicy(policySlot(task),tasks);
  return policyOwner(task,checkpoint).active?checkpoint:null;
}

export function storePolicy(id, checkpoint) {
  try{
    if(checkpoint)globalThis.localStorage.setItem(prefix+id,JSON.stringify(checkpoint));
    else globalThis.localStorage.removeItem(prefix+id);
  }catch{}
  applied.set(id,checkpoint??null);
}
