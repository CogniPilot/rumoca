import {bindWater,waterIndex} from './flight-water.mjs';
import {openRuntime} from './runtime.mjs';
import {beginWorkerJob} from '../../worker-profile.mjs';
import {scalarTable} from '../../fmu-session.mjs';
import {renderedLayout,renderPrefix} from '../../render-system.mjs';
import {flightInputs,flightReadouts} from './flight-controls.mjs';

let session, inputs, outputs, updateObstacles, bind, crash, previousInputs, lastFrame;
async function initialize({world,parameters,map}){
  const runtime=await openRuntime(world,parameters,progress=>self.postMessage({progress}));
  session=runtime.session;
  const variables=runtime.index.variables;
  const layout=renderedLayout(variables,renderPrefix(variables));
  const sensors=variables.filter(v=>v.causality==='output' && v.dimensions?.length);
  const names=[...new Set([...layout.names,...flightReadouts(variables),...scalarTable(sensors).keys()])];

  // Install the message handler before scenery modules await their renderer.
  const [placements,districts]=map ? await Promise.all([
    import('../../spawned-models.mjs'),import('./districts.mjs'),
  ]) : [];
  const water=map?.waterTriangles && variables.some(v=>v.name==='overWater') && waterIndex(map.waterTriangles);
  bind=()=>{
    previousInputs=undefined;
    crash=names.indexOf('crashTime');
    inputs=session.bind_inputs(JSON.stringify(flightInputs(variables)));
    outputs=session.bind_outputs(JSON.stringify(names));
    lastFrame=session.read_bound(outputs);
    if(!map)return;
    const obstacles=placements.bindPlacedObstacles(session,runtime.index);
    const updateWater=water && bindWater(session,water,names);
    const pose=layout.offsets.pose;
    let previous;
    updateObstacles=()=>{
      const east=lastFrame[pose],north=lastFrame[pose+1];
      if(updateWater)updateWater(east,north,lastFrame);
      if(!obstacles)return;
      const boxes=districts.districtObstacles(map,east,north,obstacles.capacity);
      if(previous?.length===boxes.length && boxes.every((box,i)=>box===previous[i]))return;
      obstacles.write(boxes);
      previous=boxes;
    };
  };
  bind();
  const fixed=variables.filter(v=>/parameter/i.test(v.causality) && /^(world|aircraft)\./.test(v.name)
    && ['Float64','Boolean','Int64','Enumeration'].includes(v.type));
  const keys=[...scalarTable(fixed).keys()];
  const values=session.read_values(JSON.stringify(keys));
  return {index:runtime.index,names,parameters:new Map(keys.map((name,i)=>[name,values[i]]))};
}

self.onmessage=async ({data})=>{
  const job=beginWorkerJob(data.open?'Load flight':'Advance flight',data.open?0:data.steps.length*data.dt*1000);
  try{
    const init=data.open?await initialize(data.open):undefined;
    if(data.respawn){
      session.reset();
      bind();
    }
    for(const controls of data.steps){
      updateObstacles?.();
      if (!previousInputs || controls.some((v,j)=>v!==previousInputs[j])) {
        session.write_bound(inputs,controls);
        previousInputs=controls;
      }
      job?.phase('Controls and scenery','input');
      session.step(data.dt);
      job?.phase('Advance model','solve');
      lastFrame=session.read_bound(outputs);
      job?.phase('Read outputs','io');
      if(lastFrame[crash]>=0)break;
    }
    // Retain the committed frame in the worker for the next terrain query.
    const frame=lastFrame.slice();
    self.postMessage({init,frame,time:session.time()},[frame.buffer]);
  }catch(error){
    self.postMessage({error:error.message});
  }finally{job?.finish();}
};
