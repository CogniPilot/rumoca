import {createProfiledWorker} from '../../worker-profile.mjs';

// Only the worker owns the running FMU. Render, audio and contact overlays
// consume the same committed frame. Keep at most one control batch in flight.
export function openFlight(world,parameters,signal,map,onProgress){
  const worker=createProfiledWorker(new URL('./flight-worker.mjs',import.meta.url),'Flight physics');
  return new Promise((resolve,reject)=>{
    let current, pending, fault, crash, busy=false, dt;
    const queue=[];
    function dispatch(){
      if (busy || !queue.length) return;
      busy=true;
      worker.postMessage({dt,steps:queue.splice(0,2)});
    }
    const stop=error=>{
      fault=error;
      worker.terminate();
      reject(error);
    };
    signal.addEventListener('abort',()=>stop(signal.reason),{once:true});
    worker.onerror=event=>stop(new Error(event.message));
    worker.onmessage=({data})=>{
      if(data.progress)return onProgress?.(data.progress);
      if(data.error)return stop(new Error(data.error));
      if(!data.init){
        busy=false;
        pending=data;
        if(data.frame[crash]>=0)queue.length=0;
        else dispatch();
        return;
      }
      const {index,names,parameters:fixed}=data.init;
      current=data;
      const offsets=new Map(names.map((name,i)=>[name,i]));
      function bind(json){
        const indices=JSON.parse(json).map(name=>{
          if(!offsets.has(name))throw Error('Unpublished flight output '+name);
          return offsets.get(name);
        });
        const start=indices[0];
        return indices.every((value,i)=>value===start+i)
          ? frame=>frame.subarray(start,start+indices.length)
          : frame=>Float64Array.from(indices,i=>frame[i]);
      }
      crash=offsets.get('crashTime');
      const session={
        get crashed(){return current.frame[crash]>=0;},
        respawn(){
          if(!this.crashed || busy || pending)return;
          busy=true;
          worker.postMessage({respawn:true,steps:[]});
        },
        time:()=>current.time,
        bind_outputs:bind,
        read_bound:read=>read(current.frame),
        read_values:json=>Float64Array.from(JSON.parse(json),name=>{
          if(!fixed.has(name))throw Error('Unknown flight parameter '+name);
          return fixed.get(name);
        }),
        advance(owed,step,pilot,paused){
          if(fault)throw fault;
          if(paused)queue.length=0;
          if(pending){
            const restarting=this.crashed;
            current=pending;
            pending=undefined;
            if(restarting || this.crashed)return owed;
          }
          if(this.crashed)return owed;
          dt=step;
          const count=Math.min(Math.floor(owed/dt),Math.floor(.25/dt)-queue.length);
          for(let i=0;i<count;i++)queue.push(pilot.step(dt).slice());
          dispatch();
          return count*dt;
        },
      };
      resolve({session,index});
    };
    worker.postMessage({open:{world,parameters,map},steps:[]});
  });
}
