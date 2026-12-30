import {beginWorkerJob} from './worker-profile.mjs';
import {loadInstance} from './fmi3/instance.mjs';
let model,field,time=0,running=false,rpm=0,wire=Array(8).fill(0),loaded,timer;
const dt=.0025;
async function init(){
  model=await loadInstance('../assets/yru-tunnel/TunnelRoom',{dt,fanRpm:0,wire});
  field=new Float64Array(model.get('field').length);
  self.postMessage({axes:model.getMany(['x','y','z'])});
}
function step(){
  timer=undefined;if(!running)return;
  const job=beginWorkerJob('Advance room flow',35);
  try{
    const start=performance.now();model.set('fanRpm',rpm);model.set('wire',wire);
    do{
      model.set('prior',field);model.advance(dt);model.get('field',field);time+=dt;
    }while(performance.now()-start<35);
    job?.phase('Room flow solver', 'solve');
    if(!field.every(Number.isFinite))throw Error('Unstable room field');
    const snapshot=Float32Array.from(field);self.postMessage({field:snapshot,time},[snapshot.buffer]);
    job?.phase('Publish field', 'io');
    timer=setTimeout(step,5);
  }catch(error){running=false;self.postMessage({error:error.message});}finally{job?.finish();}
}
self.onmessage=async({data})=>{
  const job=beginWorkerJob('Configure room');
  try{
    loaded??=init();await loaded;rpm=data.rpm;wire=data.wire;
    if(data.reset){field.fill(0);time=0;}
    running=data.running;if(running&&timer===undefined)step();
  }catch(error){self.postMessage({error:error.message});}finally{job?.finish();}
};
