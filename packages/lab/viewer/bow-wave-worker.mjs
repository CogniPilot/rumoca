import {loadInstance} from './fmi3/instance.mjs';
import {beginWorkerJob} from './worker-profile.mjs';

let model;
self.onmessage=async({data:{parameters,sources,speed,budgetMs}})=>{
  const job=beginWorkerJob('Advance bow waves',budgetMs);
  try{
    model??=await loadInstance('BowWavePatch',parameters);
    model.set('sources',sources);
    model.set('relativeSpeed',speed);
    job?.phase('Bow inputs','input');
    const started=performance.now();
    model.advance(.01);
    job?.phase('Bow wave solve','waves');
    const [height,foam,spray]=parameters.breakingBows?model.getMany(['height','foamCoverage','sprayRelease']):[model.get('height')];
    const result={bowHeight:Float32Array.from(height),wallMs:performance.now()-started};
    if(foam){
      result.bowFoam=Uint8Array.from(foam,value=>Math.round(255*value));
      result.bowSpray=Float32Array.from(spray);
    }
    job?.phase('Field readback','io');
    self.postMessage(result,Object.values(result).filter(ArrayBuffer.isView).map(a=>a.buffer));
  }catch(error){self.postMessage({error:error.message});}finally{job?.finish();}
};
