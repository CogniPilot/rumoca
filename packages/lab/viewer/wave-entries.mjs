import {impactDrop,impactView,hoistTransform} from './generated/scene-projections.mjs';
import {emitDrop} from './planing-spray.mjs';

// The ECS latches one event per site. Draw the wash across frames but only
// dispatch the impact sound and droplet buffer once per contact.
export function waveEntries(camera,audio,U,drops){
  const seen=[],wash=U.waveWash.value;
  let lastTime,lastSound=-Infinity,seed=-1;
  return (events,time,wet,wind,spray)=>{
    if(time<lastTime){
      seen.length=0;
      lastSound=-Infinity;
      seed=-1;
      drops.clear();
    }
    lastTime=time;
    let score=0,loudest,count=0;
    const q=camera.quaternion,listener=camera.position;
    const right=hoistTransform(q.x,q.y,q.z,q.w,1,0,0,0,0,0);
    for(let k=0;k+6<events.length;k+=7){
      const stamp=events[k+2],speed=events[k+3];
      if(!speed)continue;
      const x=events[k+4],y=events[k+5],z=events[k+6];
      const event=impactView(stamp,speed,time,lastSound,x,y,z,
        listener.x,listener.y,listener.z,right.x,right.y,right.z,score);
      if(!event.visible)continue;
      if(event.mark&&count<wash.length)wash[count++].set(x,y,event.wash,0);
      if(seen[k]===stamp)continue;
      seen[k]=stamp;
      if(spray)for(let i=0;i<event.count;i++){
        const drop=impactDrop(x,y,z,time,wind[0],wind[1],event.rise,i,seed);
        seed=drop.nextSeed;
        emitDrop(drops,drop);
      }
      if(event.audible){
        score=event.score;
        loudest=[event.distance,event.pan,wet,speed,'hull'];
      }
    }
    U.waveWashCount.value=count;
    if(spray)drops.draw(time);
    else drops.clear();
    if(audio.audible&&loudest){
      audio.waterSlap(...loudest);
      lastSound=time;
    }
  };
}
