export const directProfile='fmi3-co-simulation';

export function requireDirectCoSimulation(metadata,name){
  if(metadata.profile!==directProfile)throw Error(name+' requires a direct FMI 3 Co-Simulation export');
}

export function requireComponentCoSimulation(index){
  if(index.fmiVersion!=='3.0'||!index.exports?.includes('fmi:fmi3/co-simulation@3.0.0'))
    throw Error((index.modelName??'Component')+' requires an FMI 3 Co-Simulation export');
}

export function coSimulationClock(name,doStep){
  let time=0,fault;
  function step(size){
    const target=time+size;
    if(!Number.isFinite(size)||!Number.isFinite(target)||!(target>time))
      throw RangeError(name+' requires a finite advancing FMI communication step');
    if(fault)throw fault;
    try{
      const status=doStep(time,size);
      if(status!==0&&status!==1)throw Error(name+' FMI do-step returned status '+status);
    }catch(error){
      fault=error instanceof Error?error:Error(String(error));
      throw fault;
    }
    time=target;
  }
  return {time:()=>time,step,
    advanceTo(target){
      if(!Number.isFinite(target)||target<time)throw RangeError(name+' requires a finite FMI target at or after the current time');
      if(fault)throw fault;
      if(target>time)step(target-time);
    },
    reset(restoredTime=0){time=restoredTime;fault=undefined;}
  };
}
