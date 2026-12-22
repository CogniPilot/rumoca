import {surfaceSlap} from './regatta.mjs';

// WaveImpacts holds one event per site. A frame can span several physics
// ticks, and several frames can observe the same event.
export function waveEntries(camera,audio,U,drops){
  const seen=[],wash=U.waveWash.value;
  let lastTime,lastSound=-Infinity;
  const right=camera.position.clone(),relative=right.clone();
  return (events,time,wet,wind,spray)=>{
    if(time<lastTime){
      seen.length=0;
      lastSound=-Infinity;
      drops.clear();
    }
    lastTime=time;
    let score=0,loudest,count=0;
    right.set(1,0,0).applyQuaternion(camera.quaternion);
    for(let k=0;k<events.length;k+=7){
      const stamp=events[k+2],speed=events[k+3],age=time-stamp;
      if(!speed||age>.65||age<-.1)continue;
      const x=events[k+4],y=events[k+5],z=events[k+6];
      relative.set(x,y,z).sub(camera.position);
      const distance=relative.length(),power=Math.min(1,speed/1.8);
      if(count<wash.length&&distance<85)
        wash[count++].set(x,y,power*Math.exp(-Math.max(0,age)/.22),0);
      if(seen[k]===stamp)continue;
      seen[k]=stamp;
      if(age>.24)continue;
      if(spray&&distance<50){
        const rise=Math.min(5.4,1.45+1.24*speed);
        for(let i=0;i<24+88*power;i++){
          const angle=2.39996*i,r=Math.random(),spread=.24+.48*rise*r;
          const vx=spread*Math.cos(angle),vy=spread*Math.sin(angle);
          drops.emit(x+.075*vx,y+.075*vy,z+.035,time+.065*Math.random(),
            vx+.07*wind[0],vy+.07*wind[1],rise*(.36+.72*Math.random()),
            .008+.018*Math.random(),z,.025);
        }
      }
      const perceived=speed/(1+distance);
      if(perceived>score){
        score=perceived;
        loudest=[distance,relative.dot(right)/Math.max(1,distance),wet,speed,'hull'];
      }
    }
    U.waveWashCount.value=count;
    if(spray)drops.draw(time);
    else drops.clear();
    if(audio.audible&&loudest&&time-lastSound>.22){
      audio.waterSlap(...loudest);
      lastSound=time;
    }
  };
}

// Compatibility for standalone sessions without World.Ocean.Regatta.
export function legacyWaveEntries(T,race,ocean,motor,tender,boat,cat){
  const bow=motor?[1.65,.62,-.46]:tender?[1.39,.72,-.28]:cat?[1.52,1.02,-.31]:[.64,.36,-.1];
  const sites=[bow,[bow[0],-bow[1],bow[2]]];
  if(race.has('committeeContactVertices')){
    const hull=race.get('committeeContactVertices');
    for(const section of [1,2,3])for(const side of [0,6]){
      const sheer=3*(7*section+side),chine=sheer+(side?-3:3);
      const f=(.21-hull[chine+2])/(hull[sheer+2]-hull[chine+2]);
      sites.push([0,1,2].map(j=>(1-f)*hull[chine+j]+f*hull[sheer+j]));
    }
  }
  const events=new Float64Array(7*sites.length),point=new T.Vector3();
  const probes=sites.map(()=>surfaceSlap(.025,.22,.38));
  return (committee,time)=>{
    const local=motor?.group??tender?.group??boat?.group;
    local?.updateWorldMatrix(true,false);
    committee.updateWorldMatrix(true,false);
    sites.forEach((site,i)=>{
      const group=i<2?local:committee;
      if(!group?.visible)return;
      point.fromArray(site).applyMatrix4(group.matrixWorld);
      const z=ocean.sampleHullWater(point.x,point.y),speed=probes[i](time,point.z-z);
      if(speed)events.set([time,speed,point.x,point.y,z],7*i+2);
    });
    return events;
  };
}
