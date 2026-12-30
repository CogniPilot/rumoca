// The worker owns radio identities, the live rope plant and the last committed state.
import {
  patrolRoutes as routes, TaxiBid, TaxiStart, TaxiClock, TaxiStep, TaxiSequence, TaxiPickup, TaxiLine, TaxiGrip,
  TaxiOffer, TaxiMission, TaxiMotion, TaxiAttitude, TaxiTip, TaxiCableAxis,
} from './generated/scene-projections.mjs';

const {halfWidth,radius,bridleHeight,offeredLength,segments,tick}=routes;
export const taxiHandle=Object.freeze({halfWidth,radius,bridleHeight});
export const flightPhases=routes.phases;

export function taxiGripOffset([x,y,z],[axisX,axisY,axisZ],[beakX,beakY,beakZ]){
  const grip=TaxiGrip({x,y,z,axisX,axisY,axisZ,beakX,beakY,beakZ,halfWidth});
  if(grip.contact)return grip.offset;
}

function hangingOffset([windX,windY]){
  let line={weight:0,drag:0,x:0,y:0,z:0};
  for(let i=0;i<segments;i++){
    line=TaxiLine({first:+(i===0),length:offeredLength,segments,windX,windY,
      priorWeight:line.weight,priorDrag:line.drag,priorX:line.x,priorY:line.y,priorZ:line.z});
  }
  return line;
}

// Resolve equal bids by identity, independent of the network arrival order.
export function dispatchTaxis(drones,ducks){
  const bids=[];
  for(const d of ducks){
    const assigned=+drones.some(f=>f.passenger===d.id);
    const [beakX,beakY,beakZ]=d.beak??[];
    for(const f of drones){
      const {eligible,distance}=TaxiBid({east:f.east,north:f.north,height:f.height,beakX,beakY,beakZ,
        called:+!!d.call,unavailable:+!!d.unavailable,assigned,busy:+!!f.passenger});
      if(eligible)bids.push({id:f.id,duck:d.id,distance});
    }
  }
  bids.sort((a,b)=>a.distance-b.distance||a.id.localeCompare(b.id)||a.duck.localeCompare(b.duck));
  const assignments=new Map(),claimed=new Set();
  for(const b of bids)if(!assignments.has(b.id)&&!claimed.has(b.duck)){assignments.set(b.id,b.duck);claimed.add(b.duck);}
  return assignments;
}

export function rdd2Patrol(home,initial,time,resume,plant){
  const [homeX,homeY,homeZ]=home;
  const start=TaxiStart({stamp:time,homeZ,airborne:+!!initial,...routes});
  let [east,north,height]=resume?[resume.east,resume.north,resume.height]:initial??[homeX,homeY,start.padZ];
  let ve=resume?.ve??0,vn=resume?.vn??0,vu=resume?.vu??0;
  let phase=resume?.phase??start.phase,entered=resume?.entered??time,launched=resume?.launched??time;
  let previous=time,heading=resume?.heading??initial?.[3]??0;
  let passenger=resume?.passenger??'',rope=resume?.rope??0,targetIndex=0,nextLook=start.nextLook;
  let roll=resume?.roll??0,pitch=resume?.pitch??0,yawRate=0;
  let nodes=resume?.nodes??Array(6*segments).fill(0),pickup=resume?.pickup,gripOffset=resume?.gripOffset??0;
  let handleAxis=resume?.handleAxis??[1,0,0],handleReady=false;
  let motor=resume?.motor??0,coupled=resume?.coupled;
  const end=6*(segments-1);
  function handle(){
    return TaxiTip({east,north,height,ve,vn,vu,x:nodes[end],y:nodes[end+1],z:nodes[end+2],
      vx:nodes[end+3],vy:nodes[end+4],vz:nodes[end+5],grip:gripOffset,
      axisX:handleAxis[0],axisY:handleAxis[1],axisZ:handleAxis[2]});
  }
  function offerHandle(duck,wind,stamp){
    const [beakX,beakY,beakZ]=duck?.beak??[];
    const oriented=Number.isFinite(duck?.pickupYaw);
    const pose=TaxiPickup({beakX,beakY,beakZ,beakHeight:duck?.beakHeight,oriented:+oriented,yaw:oriented?duck.pickupYaw:0,
      prior:+!!pickup,priorX:pickup?.[0]??0,priorY:pickup?.[1]??0,ready:+(duck?.pickupReady===true),
      available:+!!(duck&&!duck.unavailable)});
    handleReady=false;
    if(!pose.valid)return;
    if(pose.refresh){
      pickup=[pose.centerX,pose.centerY,pose.centerZ];
      handleAxis=[pose.axisX,pose.axisY,0];
    }
    const drift=hangingOffset(wind),tip=handle();
    const offset=taxiGripOffset([tip.centerX,tip.centerY,tip.centerZ],handleAxis,duck.beak);
    const offer=TaxiOffer({east,north,height,speed:tip.speed,pickupX:pickup[0],pickupY:pickup[1],pickupZ:pickup[2],
      driftX:drift.x,driftY:drift.y,driftZ:drift.z,centerX:tip.centerX,centerY:tip.centerY,centerZ:tip.centerZ,
      tipSpeed:tip.tipSpeed,rope,length:offeredLength,grab:+!!duck.grab,contact:+(offset!==undefined)});
    handleReady=!!offer.ready;
    if(offer.attach){
      gripOffset=offset;
      coupled=Number.isFinite(duck.clock)?{flight:stamp,rider:duck.clock}:undefined;
    }
    return offer;
  }
  function cableStep(dt,lastPaid,wind,motion,duck){
    const velocity=[ve,vn,vu];
    const axes=[east,north,height].map((position,i)=>TaxiCableAxis({position,velocity:velocity[i],wind:wind[i]??0,
      beak:duck?.beak?.[i]??0,beakRate:duck?.beakVelocity?.[i]??0,dt,grip:gripOffset,axis:handleAxis[i]}));
    plant.set('previous',nodes);plant.set('elapsed',dt);plant.set('paidLength',rope);plant.set('previousLength',lastPaid);
    plant.set('relativeWind',axes.map(a=>a.relativeWind));plant.set('anchorAcceleration',[motion.ax,motion.ay,motion.az]);
    plant.set('grasp',motion.attached);
    if(motion.attached){
      plant.set('jaw',axes.map(a=>a.jaw));plant.set('jawVelocity',axes.map(a=>a.jawVelocity));
      plant.set('gripLimit',duck.capacity??routes.defaultLimit);
    }
    nodes=plant.get('nodes');
  }
  return function advance(requested,{deck,actors,ducks,wind=[0,0,0],dispatch}){
    const riderNow=ducks.find(d=>d.id===passenger)?.clock;
    const {stamp,duration}=TaxiClock({requested,previous,phase,tick,coupled:+!!(coupled&&Number.isFinite(riderNow)),
      riderNow:riderNow??0,flight:coupled?.flight??0,rider:coupled?.rider??0});
    previous=stamp;
    let remaining=duration;
    for(;;){
      const {dt,now,rest}=TaxiStep({stamp,remaining,tick});
      if(!dt)break;
      remaining=rest;
      const caller=dispatch&&ducks.find(d=>d.id===dispatch&&d.call);
      const step=TaxiSequence({phase,stamp:now,launched,entered,nextLook,occupied:+!!passenger,called:+!!caller});
      if(step.accept){passenger=caller.id;pickup=undefined;gripOffset=0;}
      launched=step.launchTime;
      nextLook=step.lookTime;
      targetIndex+=step.advanceTarget;
      const [targetX,targetY,targetZ]=actors?.length?actors[targetIndex%actors.length]:home;
      const duck=ducks.find(d=>d.id===passenger);
      const offer=step.offering?offerHandle(duck,wind,now):undefined;
      const goal=TaxiMission({phase,entered,stamp:now,mode:step.mode,age:step.age,sinceLaunch:step.sinceLaunch,occupied:+!!passenger,
        releaseRider:+!!(!duck||duck.release),supported:+!!duck?.supported,beakHeight:duck?.beakHeight??0,
        east,north,height,homeX,homeY,homeZ,deckX:deck?.[0],deckY:deck?.[1],deckZ:deck?.[2],padHeight:routes.padHeight,
        targetX,targetY,targetZ,length:offeredLength,offerX:offer?.goalX??0,offerY:offer?.goalY??0,offerZ:offer?.goalZ??0,
        paid:offer?.paid??0,valid:+!!offer,attach:offer?.attach??0,lineX:nodes[end],lineY:nodes[end+1],lineZ:nodes[end+2],
        grip:gripOffset,axisX:handleAxis[0],axisY:handleAxis[1]});
      if(goal.drop)passenger='';
      entered=goal.nextEntered;
      phase=goal.nextPhase;
      const motion=TaxiMotion({east,north,height,ve,vn,vu,goalX:goal.goalX,goalY:goal.goalY,goalZ:goal.goalZ,
        speed:goal.speed,rope,requested:goal.requested,dt,phase,park:goal.park});
      east=motion.nextEast;north=motion.nextNorth;height=motion.nextHeight;
      ve=motion.nextVe;vn=motion.nextVn;vu=motion.nextVu;
      const lastPaid=rope;
      rope=motion.paid;
      if(motion.cableActive)cableStep(dt,lastPaid,wind,motion,duck);
      else nodes.fill(0);
      const view=TaxiAttitude({dt,phase,attached:motion.attached,lift:duck?.force?.[2]??0,
        ax:motion.ax,ay:motion.ay,az:motion.az,ve,vn,look:goal.look,east,north,targetX,targetY,motor,heading,roll,pitch});
      motor=view.nextMotor;heading=view.nextHeading;roll=view.nextRoll;pitch=view.nextPitch;yawRate=view.yawRate;
    }
    const tip=handle();
    return {east,north,height,heading,speed:tip.speed,ve,vn,vu,orbit:routes.orbit,phase,rope,passenger,launched,entered,
      roll,pitch,yawRate,motor,coupled,nodes,pickup,gripOffset,handleAxis,handleReady,
      tip:[tip.tipX,tip.tipY,tip.tipZ],tipVelocity:[tip.tipVx,tip.tipVy,tip.tipVz],time:stamp};
  };
}
