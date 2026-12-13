import {beginWorkerJob} from './worker-profile.mjs';
import {loadInstance} from './fmi3/instance.mjs';
import {createPlayablePolicy} from './live-policy-actor.mjs';
import {gullTask} from './wildlife-training-tasks.mjs';
import {sampleLoads} from './wildlife-loads.mjs';

let model,level,checkpoint;
const fly=createPlayablePolicy(gullTask);
self.onmessage=async({data})=>{
  const job=beginWorkerJob('Fly',data.steps*10);
  try{
    if(data.seed){model=await loadInstance('HerringGull',data.seed);level=data.seed.seaLevel;}
    if('checkpoint' in data)checkpoint=data.checkpoint;
    for(const [key,value] of Object.entries(data.inputs))model.set(key,value);
    if(!data.scenario||!fly(model,data.scenario,checkpoint))model.set('pilot',data.pilot);
    job?.phase('Flight controller','control');
    const delta=data.seaLevel-level;
    model.set('surfaceVerticalSpeed',Math.max(-2,Math.min(2,delta/(.01*data.steps))));
    for(let j=1;j<=data.steps;j++){model.set('seaLevel',level+j*delta/data.steps);model.advance(.01);}
    level=data.seaLevel;
    job?.phase('Flight dynamics','solve');
    const pose=model.getMany(['x','wings','memory','surfaceMotion','joints','flowMemory','lateralSpeed','paddleState','webSpread','launchWakePower','tailState']).flat();
    const loads=data.inspect?sampleLoads(model,'gull'):undefined;
    job?.phase('Pose and loads','io');
    self.postMessage({pose,loads});
  }catch(error){self.postMessage({error:error.message});}finally{job?.finish();}
};
