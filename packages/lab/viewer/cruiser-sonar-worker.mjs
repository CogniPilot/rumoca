import {beginWorkerJob} from './worker-profile.mjs';
import {loadInstance} from './fmi3/instance.mjs';
const sonar=loadInstance('CruiserImagingSonar',{});
self.onmessage=async ({data})=>{
  const job=beginWorkerJob('Sonar scan',400,{wallClock:true});
  try{
    const model=await sonar;
    model.set('pose',data.pose);
    const fish=new Float64Array(model.get('fish').length);fish.set(data.fish.subarray(0,fish.length));
    model.set('fish',fish);model.set('animals',data.animals);model.set('waterLevel',data.level);
    model.set('rangeLimit',data.range);model.set('halfBearing',data.halfBearing);
    job?.phase('Prepare pose and targets', 'input');
    const rows=model.get('returns'),echoes=[];
    for(let i=0;i<rows.length;i+=4)if(rows[i+3])echoes.push(...rows.slice(i,i+4),i/4);
    job?.phase('Evaluate and filter returns', 'solve');
    const packet=Float32Array.from(echoes);
    self.postMessage({echoes:packet,range:data.range},[packet.buffer]);
    job?.phase('Publish echoes', 'io');
  }catch(error){self.postMessage({error:error.message});}finally{job?.finish();}
};
