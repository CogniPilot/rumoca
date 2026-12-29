import {
  WalkApproach, WalkChorus, WalkDrive, WalkEdge, WalkFollow, WalkLook, WalkNearest, WalkOffset, WalkPoint, WalkSchedule,
} from './generated/scene-projections.mjs';

function patrolRoute(centerline){
  let length=0,centerX=0,centerY=0;
  const segments=centerline.map(([x,y],index)=>{
    const [nextX,nextY]=centerline[(index+1)%centerline.length],offset=length;
    const edge=WalkEdge({x,y,nextX,nextY,count:centerline.length,offset,sumX:centerX,sumY:centerY});
    length=edge.length;centerX=edge.centerX;centerY=edge.centerY;
    return {x,y,dx:edge.dx,dy:edge.dy,size:edge.size,offset,end:length};
  }).filter(edge=>edge.size>0);
  function pointAt(progress,lane=0){
    const {along}=WalkOffset({progress,length});
    const edge=segments.find(part=>along<part.end)??segments[0];
    return WalkPoint({...edge,along,lane});
  }
  function nearest(east,north){
    let best;
    for(const {x,y,dx,dy,size,offset} of segments){
      const sample=WalkNearest({x,y,dx,dy,size,offset,east,north});
      if(!best||sample.distance<best.distance)best=sample;
    }
    return best;
  }
  return {pointAt,nearest,length,centerX,centerY};
}

export function boardwalkPatrol(centerline,random=Math.random,rollers=false,slot=1){
  const route=patrolRoute(centerline);
  const schedule=stamp=>WalkSchedule({slot,stamp,draw:random()});
  const {startOffset,firstLook}=schedule(0);
  const {east:x,north:y}=route.pointAt(startOffset);
  let last,nextLook=firstLook,glance,approachSide,arrived;
  return {site:{x,y},command({position,heading,time,choraleTarget,choraleSlot,choraleRank,sitNearby}){
    if(time===0){glance=undefined;nextLook=schedule(0).firstLook;}
    const {x:east,y:north}=position;
    function drive({speed,error}){
      const twist=WalkDrive({east,north,heading,lastX:last?.east??east,lastY:last?.north??north,
        lastHeading:last?.heading??heading,stamp:time,lastStamp:last?.time??time,forward:last?.forward??0,
        yawRate:last?.yawRate??0,speed,error,rollers:+rollers});
      last={east,north,heading,time,forward:twist.nextForward,yawRate:twist.nextRate};
      return [twist.surge,0,twist.yaw];
    }
    const {progress,distance}=route.nearest(east,north);
    if(!choraleTarget){approachSide=arrived=undefined;}
    else{
      const {x:singerX,y:singerY,z:singerUp}=choraleTarget;
      const singer=route.nearest(singerX,singerY);
      const seat=WalkChorus({singerGap:singer.distance,singerUp,up:position.z,singerAlong:singer.progress,progress,
        length:route.length,priorSide:approachSide??0,slot:choraleSlot??slot,ranked:+(choraleRank!=null),rank:choraleRank??0});
      if(seat.join){
        approachSide=seat.side;
        const at=route.pointAt(seat.seat,seat.lane),goal=route.pointAt(seat.waypoint,seat.lane);
        const motion=WalkApproach({east,north,heading,goalX:goal.east,goalY:goal.north,seatX:at.east,seatY:at.north,
          singerX,singerY,stamp:time,seatedAt:arrived??time,rollers:+rollers});
        if(motion.arrived)arrived??=time;
        else arrived=glance=undefined;
        if(motion.sit)sitNearby();
        return drive(motion);
      }
    }
    const look=WalkLook({east,north,centerX:route.centerX,centerY:route.centerY,heading,gap:distance,progress,
      stamp:time,nextLook,looking:+!!glance,priorHeading:glance?.heading??0,priorExpiry:glance?.expires??0,
      waiting:+(glance?.until!==undefined),until:glance?.until??0});
    const until=look.hold?schedule(time).until:glance?.until;
    if(look.watch){
      glance={heading:look.bearing,expires:look.expires,until};
      return drive({speed:0,error:look.error});
    }
    if(look.releaseLook){glance=undefined;nextLook=schedule(time).nextLook;}
    const goal=route.pointAt(look.waypoint);
    return drive(WalkFollow({east,north,heading,goalX:goal.east,goalY:goal.north,gap:distance,rollers:+rollers}));
  }};
}

export async function spawnBoardwalkPatrol(T,scene,walk,ground,footstep,canAdvance,signal,rollers=false,slot=1){
  const {playMicroduck}=await import('./microduck-play.mjs');
  const patrol=boardwalkPatrol(walk.centerline,Math.random,rollers,slot);
  return playMicroduck(T,scene,patrol.site,walk,ground,footstep,canAdvance,signal,patrol.command,rollers);
}
