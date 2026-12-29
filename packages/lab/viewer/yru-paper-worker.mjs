import {beginWorkerJob} from './worker-profile.mjs';
import {prepareInstance} from './fmi3/instance.mjs';

const factories=new Map(),models=new Map();
async function evaluate(name,inputs){
  if(!factories.has(name))factories.set(name,prepareInstance('../assets/yru-tunnel/'+name));
  const factory=await factories.get(name);
  if(!models.has(name))models.set(name,await factory(inputs));
  else{
    const model=models.get(name);
    for(const [key,value] of Object.entries(inputs))model.set(key,value);
    model.advance(.01);
  }
  return models.get(name);
}
let setup,result,traceKey,tracks,wakeKey,wakeFrames,sliceKey,slice;
async function solve({panels,jet,readings,wire,showStreams,density,plane,showWake},job){
  const corners=panels.flat(2),key=JSON.stringify([corners,jet,wire,readings]),start=performance.now();
  if(setup!==key){
    const system=await evaluate('AC33Lattice',{corners,jet,wire});
    const [gamma,effective]=system.getMany(['gamma','effective']);
    const recovery=await evaluate('AC33SectionPressure',{corners,jet,gamma,effective,chord:readings.map(p=>p[0]),measured:readings.flatMap(p=>p.slice(1).map(v=>v??0))});
    const [lee,windward,tapCp,tapError]=recovery.getMany(['lee','windward','tapCp','tapError']);
    if(![...lee,...windward,...tapCp,...tapError].every(Number.isFinite))throw Error('Non-finite pressure result');
    setup=key;result={lee,windward,gamma,tapCp,tapError};traceKey=wakeKey=sliceKey=null;
  }
  job?.phase('Lattice and surface pressure', 'solve');
  const {gamma,lee,windward}=result;
  if(showStreams&&jet>0&&traceKey!==density){
    tracks=[];
    const tracer=await evaluate('AC33Field',{corners,jet,gamma,wire,seed:[-1.6,0,1]});
    for(let j=0;j<3+density*2;j++)for(let i=-density*2;i<=density*2;i++){
      tracer.set('seed',[-1.6,(i+(j%2)*.35)*.38/(density*2),.72+j*2.0/(2+density*2)]);
      tracer.advance(.01);
      const [path,speed,travel]=tracer.getMany(['path','speed','travel']);
      tracks.push({path,speed,travel});
    }
    traceKey=density;
  }
  job?.phase('Streamlines', 'solve');
  if(showWake&&jet>.05&&wakeKey!==key){
    let oldRows=0,oldGamma=new Float64Array(40),oldWake=new Float64Array(1440),oldStrength=new Float64Array(120);
    wakeFrames=[];
    for(let age=0;age<12;age++){
      const wake=await evaluate('AC33Wake',{corners,jet,wire,oldGamma,oldWake,oldStrength,oldRows});
      let dt;[oldRows,oldGamma,oldWake,oldStrength,dt]=wake.getMany(['rows','gamma','wake','strength','stepTime']);
      if(oldRows!==age+1||!oldStrength.every(Number.isFinite))throw Error('Wake solution rejected at step '+(age+1));
      wakeFrames.push({rows:oldRows,points:oldWake,strength:oldStrength,time:dt*(age+1)});
    }
    wakeKey=key;
  }
  job?.phase('Wake', 'solve');
  const planeKey=JSON.stringify(plane);
  if(plane&&sliceKey!==planeKey){
    const model=await evaluate('AC33Slice',{corners,jet,gamma,wire,...plane});
    const [points,velocity,speed,curl]=model.getMany(['points','velocitySample','speed','curl']);
    if(!curl.every(Number.isFinite))throw Error('Non-finite vorticity');
    slice={points,velocity,speed,curl};sliceKey=planeKey;
  }
  return {lee,windward,tapCp:result.tapCp,tapError:result.tapError,tracks:showStreams&&jet>0?tracks:[],slice:plane?slice:null,
    wake:showWake&&jet>.05?wakeFrames:[],elapsed:performance.now()-start};
}
let pending,busy=false;
self.onmessage=async ({data})=>{
  pending=data;if(busy)return;busy=true;
  while(pending){
    const request=pending;pending=null;
    const job=beginWorkerJob('Compute sail pressure');
    try{self.postMessage({id:request.id,...await solve(request,job)});}
    catch(error){self.postMessage({id:request.id,error:error.message});setup=null;}finally{job?.finish();}
  }
  busy=false;
};
