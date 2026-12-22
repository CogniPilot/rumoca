// Shallow water in a rectangular well, aligned with the boat's forward
// and starboard axes. The plant supplies the mean depth at every step.
// Closed walls reflect waves and each face exchanges equal volumes.
export function compartmentWater(columns,rows,length,width){
  const dx=length/(columns-1),dy=width/(rows-1),count=columns*rows;
  const depth=new Float64Array(count),u=new Float64Array(count),v=new Float64Array(count);
  const delta=new Float64Array(count),level=new Float64Array(count),priorLevel=new Float64Array(count);
  let previousTime,previousDepth=0;
  function advance(dt,forward,starboard){
    const decay=Math.exp(-dt*(.85+.04/Math.max(.01,previousDepth)));
    delta.fill(0);
    function exchange(i,j,velocity,acceleration,spacing){
      // Pressure is driven by surface elevation above the horizontal
      // datum, including varying floor elevations across the tilted boat.
      const head=(depth[j]-level[j])-(depth[i]-level[i]);
      const speed=(velocity[i]+dt*(acceleration-9.80665*head/spacing))*decay;
      // Upwind depth and a quarter-cell limit keep every donor nonnegative
      // even when it discharges through all four faces at once.
      const donor=speed>0?depth[i]:depth[j];
      velocity[i]=donor>1e-5?Math.max(-3,Math.min(3,speed)):0;
      const flux=donor*Math.max(-.25,Math.min(.25,velocity[i]*dt/spacing));
      delta[i]-=flux;delta[j]+=flux;
    }
    for(let j=0,i=0;j<rows;j++)for(let k=0;k<columns;k++,i++){
      if(k+1<columns)exchange(i,i+1,u,forward,dx);
      if(j+1<rows)exchange(i,i+columns,v,starboard,dy);
    }
    for(let i=0;i<count;i++)depth[i]+=delta[i];
  }
  // Solve for the common waterline offset after part of the floor dries
  // out. Only cells still under water can supply the excess volume.
  function fitVolume(mean){
    let excess=0,wet=0,highest=0;
    for(let i=0;i<count;i++){
      excess+=Math.max(0,depth[i])-mean;
      if(depth[i]>0)wet++;
    }
    while(excess>1e-11&&wet){
      const drop=excess/wet;
      excess=0;
      for(let i=0;i<count;i++)if(depth[i]>0){
        depth[i]-=drop;
        if(depth[i]<=0){excess-=depth[i];wet--;}
      }
    }
    for(let i=0;i<count;i++){
      depth[i]=Math.max(0,depth[i]);
      highest=Math.max(highest,depth[i]);
    }
    return highest;
  }
  function update(time,mean,forward,starboard){
    const elapsed=time-previousTime;
    const reset=!(elapsed>=0&&elapsed<=.5)||previousDepth<=0||mean<=0;
    previousTime=time;
    if(mean<=0){
      if(previousDepth>0){depth.fill(0);u.fill(0);v.fill(0);}
      previousDepth=0;
      return depth;
    }
    if(reset){u.fill(0);v.fill(0);}
    for(let i=0;i<count;i++){
      // Reproject the free surface as the hull rotates beneath it.
      // Leave some water entrained by the moving walls to excite waves.
      const shift=level[i]-priorLevel[i];
      const change=mean-previousDepth;
      const retained=change>=0?depth[i]+change:depth[i]*mean/previousDepth;
      depth[i]=reset?mean+level[i]:retained+.82*shift;
    }
    priorLevel.set(level);
    const highest=fitVolume(mean);
    if(!reset){
      const step=.3*Math.min(dx,dy)/Math.sqrt(9.80665*Math.max(.1,highest));
      const steps=Math.ceil(elapsed/Math.min(step,1/90));
      for(let i=0;i<steps;i++)advance(elapsed/steps,forward,starboard);
    }
    previousDepth=mean;
    return depth;
  }
  return {update,depth,level,u,v};
}
