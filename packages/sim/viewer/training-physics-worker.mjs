import {beginWorkerJob} from './worker-profile.mjs';
// Each worker owns independent FMI instances and one copy of the compiled plant.
import {createFmiTrainingPlant} from './training-physics.mjs';

let physics,instances=[];
async function openPlant({module,name,metadata}){
  if(module){
    const {createLocalTrainingPlant}=await import(module);
    return createLocalTrainingPlant();
  }
  return createFmiTrainingPlant(name,metadata);
}

self.onmessage=async({data})=>{
  const job=beginWorkerJob(data.op);
  try{
    if(data.op==='reset'){
      physics??=await openPlant(data.setup);
      instances=await physics.reset(data.inputs,data.outputs);
    }else if(data.op==='advance'){
      if(data.inputs.length!==instances.length)throw Error('Incomplete worker physics step');
      for(const [index,instance] of instances.entries()){
        for(const [key,value] of Object.entries(data.inputs[index]))instance.set(key,value);
      }
      job?.phase('Set plant inputs', 'input');
      await physics.advance(instances,data.dt,data.outputs);
    }else throw Error('Unknown worker physics operation');
    job?.phase(data.op==='reset'?'Initialize plants':'Advance plants', data.op==='reset'?'input':'solve');
    postMessage({rows:instances.map(instance=>instance.getMany(data.outputs))});
  }catch(error){
    physics?.close();
    instances=[];
    postMessage({error:error.message});
  }finally{job?.finish();}
};
