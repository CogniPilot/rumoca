import {beginWorkerJob} from './worker-profile.mjs';
import {createPlayablePolicy} from './live-policy-actor.mjs';
import {basinTask} from './vehicle-training-tasks.mjs';
import {createWakeDisplayGrid} from './onrt-wake-display.mjs';
import {loadBasin,period,wakeStep} from './onrt-basin.mjs';

let basin,checkpoint,key;
const steer=createPlayablePolicy(basinTask);
const displayGrid=createWakeDisplayGrid(64,period);
function frame(state){
  const tile=basin.wake.get('wakeHeight',new Float32Array(64*64));
  return {state,tile,display:displayGrid(tile,state.east,state.north)};
}
self.onmessage=async ({data})=>{
  const job=beginWorkerJob(data.type,data.type==='step'?data.steps*wakeStep*1000:undefined);
  try {
    if(data.type==='init') {
      basin=await loadBasin(data.inputs);
      postMessage({ready:true,first:frame(basin.snapshot())});
    } else if(data.type==='step' && basin) {
      for(const [key,value] of Object.entries(data.inputs)) basin.vessel.set(key,value);
      const policyKey=data.policy&&JSON.stringify(data.policy.weights);
      if(policyKey!==key){key=policyKey;checkpoint=data.policy;}
      const target={speed:2*data.inputs.shaftDemand/900,turn:.3*data.inputs.helm/35};
      const frames=[];
      for(let i=0;i<data.steps;i++){
        steer(basin.vessel,target,checkpoint);
        job?.phase('Controls', 'input');
        const state=basin.advance();
        job?.phase('Vessel and wake solve', 'solve');
        frames.push(frame(state));
        job?.phase('Wake readback', 'io');
      }
      postMessage({frames},frames.flatMap(f=>[f.tile.buffer,f.display.buffer]));
    }
  } catch(error) { postMessage({error:String(error)}); }finally{job?.finish();}
};
