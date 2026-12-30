// Limit how much wall time an offline simulation can catch up after a stall.
export const offlineCatchUpSeconds=.25;

// A worker may start its next batch ahead of another worker's committed state.
// Measure progress from joining the session so spawns and resets keep local time.
export function simulationProgress(leadSeconds){
  const clocks=new Map();
  const waiting=new Map();
  function limit(id){
    const clock=clocks.get(id);
    let limit=Infinity;
    for(const [other,peer] of clocks){
      if(other!==id)limit=Math.min(limit,peer.anchor+peer.last-peer.origin);
    }
    return limit+leadSeconds-clock.anchor+clock.origin;
  }
  function wakeReady(){
    for(const [id,request] of waiting){
      if(request.time>limit(id)+1e-9)continue;
      waiting.delete(id);
      const clock=clocks.get(id);
      queueMicrotask(()=>{if(clocks.get(id)===clock)request.resume();});
    }
  }
  return {
    add(id,time,anchor){waiting.delete(id);clocks.set(id,{origin:time,last:time,anchor});},
    remove(id){waiting.delete(id);if(clocks.delete(id))wakeReady();},
    update(id,time,anchor){
      const clock=clocks.get(id);
      if(time===clock.last)return;
      if(time<clock.last){clock.origin=time;clock.anchor=anchor;}
      clock.last=time;
      wakeReady();
    },
    canStep(id,time,resume){
      if(time<=limit(id)+1e-9)return true;
      if(resume)waiting.set(id,{time,resume});
      return false;
    },
    limit
  };
}
