import {
  floodColumn,floodDrain,floodDrawdown,floodExchange,floodFrame,floodGrid,floodStep,hullGrid,
} from './generated/scene-projections.mjs';

// Store one velocity for each interior face. A transfer leaves one cell and enters its neighbour.
export function compartmentWater(columns,rows,length,width){
  const {dx,dy,count}=floodGrid(columns,rows,length,width);
  const depth=new Float64Array(count),u=new Float64Array(count),v=new Float64Array(count);
  const delta=new Float64Array(count),level=new Float64Array(count),priorLevel=new Float64Array(count);
  const neighbours=Array.from({length:count},(_,i)=>hullGrid(columns,rows,i,0));
  let previousTime,previousDepth=0;
  function advance(dt,forward,starboard,decay){
    delta.fill(0);
    function exchange(i,j,velocity,acceleration,spacing){
      if(j<0)return;
      const {speed,flux}=floodExchange(depth[i],depth[j],level[i],level[j],velocity[i],dt,acceleration,spacing,decay);
      velocity[i]=speed;
      delta[i]-=flux;delta[j]+=flux;
    }
    for(let i=0;i<count;i++){
      exchange(i,neighbours[i].across,u,forward,dx);
      exchange(i,neighbours[i].along,v,starboard,dy);
    }
    for(let i=0;i<count;i++)depth[i]+=delta[i];
  }
  function fitVolume(mean,reset){
    let excess=0,wet=0;
    for(let i=0;i<count;i++){
      const cell=floodColumn(depth[i],previousDepth,mean,level[i],priorLevel[i],reset);
      depth[i]=cell.height;
      excess+=cell.excess;
      wet+=cell.wet;
    }
    priorLevel.set(level);
    for(;;){
      const {drop}=floodDrawdown(excess,wet);
      let highest=0;
      excess=0;
      for(let i=0;i<count;i++){
        const cell=floodDrain(depth[i],drop);
        depth[i]=cell.height;
        excess+=cell.excess;
        wet-=cell.remove;
        highest=Math.max(highest,cell.height);
      }
      if(!drop||!excess)return highest;
    }
  }
  function update(time,mean,forward,starboard){
    const elapsed=time-(previousTime??time);
    const {reset,dry,clear}=floodFrame(elapsed,previousDepth,mean);
    previousTime=time;
    if(clear){u.fill(0);v.fill(0);}
    if(dry){
      if(clear)depth.fill(0);
      previousDepth=0;
      return depth;
    }
    const highest=fitVolume(mean,reset);
    if(!reset){
      const {steps,dt,decay}=floodStep(elapsed,dx,dy,highest,previousDepth);
      for(let i=0;i<steps;i++)advance(dt,forward,starboard,decay);
    }
    previousDepth=mean;
    return depth;
  }
  return {update,depth,level,u,v};
}
