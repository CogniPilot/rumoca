import {beginWorkerJob} from './worker-profile.mjs';
import {loadInstance} from './fmi3/instance.mjs';
let model;
self.onmessage=async ({data})=>{
  const job=beginWorkerJob(data.init?'Initialize wave field':'Advance waves',data.init?undefined:100);
  try{
    const started=data.profile?performance.now():0;
    let inputEnd,solveEnd;
    if(data.init){
      model=await loadInstance('WakeSpectrum',data.init);
    }else{
      const {inspect,profile,...inputs}=data;
      for(const [name,value] of Object.entries(inputs))model.set(name,value);
      job?.phase('Control inputs', 'input');
      if(profile)inputEnd=performance.now();
      model.advance(.1);
      job?.phase('FMI solve', 'waves');
      if(profile)solveEnd=performance.now();
    }
    const height=Float32Array.from(model.get('height'));
    const wake=data.omitWake || data.init?.omitWake ? undefined : Float32Array.from(model.get('wakeHeight'));
    const result={height,wake,origin:[model.get('driftE'),model.get('driftN')],period:model.get('period'),
      strips:wake||data.inspect?model.get('sourceStrips'):undefined,sections:model.get('sectionHeight'),
      incident:model.get('incident'),load:model.get('waveLoad')};
    if(data.profile&&!data.init){
      const finished=performance.now();
      result.profile={startedAt:performance.timeOrigin+started,finishedAt:performance.timeOrigin+finished,
        waveFmu:{modelName:'WakeSpectrum',wallMs:solveEnd-inputEnd},
        phases:[['Control input',inputEnd-started],['Wave FMI solve¹',solveEnd-inputEnd],
          ['FMI output readback',finished-solveEnd]]};
    }
    job?.phase('Field readback', 'io');
    self.postMessage(result,wake?[height.buffer,wake.buffer]:[height.buffer]);
  }catch(error){self.postMessage({error:error.message});}finally{job?.finish();}
};
