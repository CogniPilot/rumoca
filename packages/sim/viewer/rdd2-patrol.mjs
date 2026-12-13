// The harbor's NPC patrol uses a bounded-acceleration flight trajectory. All
// coordinates are ENU metres; mission timers advance on the shared sea clock.
const norm=(a,b)=>Math.hypot(...a.map((x,i)=>x-b[i]));
const clamp=(x,lo,hi)=>Math.max(lo,Math.min(hi,x));
const above=(point,height)=>[point[0],point[1],point[2]+height];
export const taxiHandle=Object.freeze({halfWidth:.075,radius:.005,bridleHeight:.065});
const contactRadius=.022;

function pickupPose(duck){
  if(!Number.isFinite(duck.pickupYaw))return {center:above(duck.beak,.067-duck.beakHeight),axis:[1,0,0]};
  const c=Math.cos(duck.pickupYaw),s=Math.sin(duck.pickupYaw);
  // The Pollen ground-pick closes about 38 mm behind the resting beak and
  // 24 mm above the support surface in both actuator modes.
  return {center:[duck.beak[0]-.038*c,duck.beak[1]-.038*s,duck.beak[2]-duck.beakHeight+.024],axis:[-s,c,0]};
}

export function taxiGripOffset(center,axis,beak){
  const delta=beak.map((value,i)=>value-center[i]);
  const offset=clamp(delta.reduce((sum,value,i)=>sum+value*axis[i],0),-taxiHandle.halfWidth,taxiHandle.halfWidth);
  const contact=center.map((value,i)=>value+offset*axis[i]);
  if(norm(beak,contact)<=contactRadius)return offset;
}

function hangingOffset(length,wind){
  // Static balance of the six Modelica line elements near their vertical
  // position. Wind displaces the handle even with the aircraft stationary.
  const span=length/6;
  const windSpeed=Math.hypot(wind[0],wind[1]);
  let weight=.05*9.80665,drag=.66*.002*windSpeed;
  const offset=[0,0,0];
  for(let i=0;i<6;i++){
    weight+=(.025*span+.002)*9.80665;
    drag+=.66*.006*span*windSpeed;
    const horizontal=drag*windSpeed,tension=Math.hypot(horizontal,weight);
    const stretched=span+tension/1000;
    offset[0]+=stretched*drag*wind[0]/tension;
    offset[1]+=stretched*drag*wind[1]/tension;
    offset[2]-=stretched*weight/tension;
  }
  return offset;
}
export const flightPhases=['Launch pad','Taking off','Observing','Offering rope','Taxi to committee boat','Lowering passenger','Returning to island','Landing','Parked'];
// Rank radio bids centrally so simultaneous calls and packet order cannot double-book a drone.
export function dispatchTaxis(drones,ducks){
  const bids=[];
  for(const d of ducks)if(d.call&&!d.unavailable&&!drones.some(f=>f.passenger===d.id))
    for(const f of drones)if(!f.passenger){
      const distance=norm([f.east,f.north,f.height],d.beak);
      if(distance<=90)bids.push({id:f.id,duck:d.id,distance});
    }
  bids.sort((a,b)=>a.distance-b.distance||a.id.localeCompare(b.id)||a.duck.localeCompare(b.duck));
  const assignments=new Map(),claimed=new Set();
  for(const b of bids)if(!assignments.has(b.id)&&!claimed.has(b.duck)){assignments.set(b.id,b.duck);claimed.add(b.duck);}
  return assignments;
}
export function rdd2Patrol(home,initial,time,resume,plant){
  const position=resume?[resume.east,resume.north,resume.height]:initial?.slice(0,3)??above(home,.12),velocity=resume?[resume.ve,resume.vn,resume.vu]:[0,0,0];
  let phase=resume?.phase??(initial?2:0),entered=resume?.entered??time,launched=resume?.launched??time,previous=time,heading=resume?.heading??initial?.[3]??0;
  let passenger=resume?.passenger??'',rope=resume?.rope??0,targetIndex=0,nextLook=time+12;
  let roll=resume?.roll??0,pitch=resume?.pitch??0,yawRate=0;
  let nodes=resume?.nodes??Array(36).fill(0), pickup=resume?.pickup,gripOffset=resume?.gripOffset??0;
  let handleAxis=resume?.handleAxis??[1,0,0],handleReady=false;
  let motor=resume?.motor??0,coupled=resume?.coupled;
  const handleCenter=()=>position.map((value,i)=>value+nodes[30+i]);
  const tip=()=>handleCenter().map((value,i)=>value+gripOffset*handleAxis[i]);
  const go=(state,now)=>{phase=state;entered=now;};
  return function advance(time,{deck,actors,ducks,wind=[0,0,0],dispatch}){
    // Keep the cable and rider within one communication interval, including
    // while the passenger FMU moves into the RDD2 worker.
    const clock=ducks.find(d=>d.id===passenger)?.clock;
    if(coupled&&Number.isFinite(clock)&&(phase===4||phase===5))time=Math.max(previous,Math.min(time,coupled.flight+clock-coupled.rider+.04));
    let remaining=clamp(time-previous,0,.5);
    previous=time;
    while(remaining>1e-8){
      const dt=Math.min(.04,remaining),now=time-remaining+dt;
      remaining-=dt;
      const age=now-entered,cruise=Math.max(home[2]+4.5,6.5);
      let goal=position,requestedRope=0,speed=3.2,lookAt;
      const caller=dispatch&&ducks.find(d=>d.id===dispatch&&d.call);
      if(caller&&!passenger){
        passenger=caller.id;pickup=undefined;gripOffset=0;
        if(phase===0||phase===7||phase===8){launched=now;go(1,now);}
        else if(phase!==1)go(3,now);
      }
      const duck=ducks.find(d=>d.id===passenger);
      if(phase===0&&age>=1.5)go(1,now);
      if(phase===1){
        goal=[home[0],home[1],cruise];
        if(norm(position,goal)<.22)go(passenger?3:2,now);
      }else if(phase===2){
        if(now-launched>=180)go(6,now);
        else{
          if(now>=nextLook){targetIndex++;nextLook=now+15;}
          const target=actors.length?actors[targetIndex%actors.length]:home;
          const angle=(now-launched)*.23;lookAt=target;
          // Only observe: a rope is offered only to a MicroDuck whose player called the air taxi (dispatch).
          goal=[target[0]+3*Math.cos(angle),target[1]+3*Math.sin(angle),Math.max(cruise,target[2]+3.5)];
        }
      }else if(phase===3){
        handleReady=false;
        if(!duck||duck.unavailable||(pickup&&Math.hypot(duck.beak[0]-pickup[0],duck.beak[1]-pickup[1])>1.8)){
          passenger='';go(2,now);
        }else{
          if(!pickup||duck.pickupReady===true){
            const {center,axis}=pickupPose(duck);
            pickup=center;handleAxis=axis;
          }
          const deflection=hangingOffset(1.55,wind);
          goal=pickup.map((value,i)=>value-deflection[i]);
          speed=1.6;
          if(rope>0||norm(position,goal)<.075&&Math.hypot(...velocity)<.15)requestedRope=1.55;
          const center=handleCenter();
          handleReady=rope>1.48&&norm(center,pickup)<.018&&Math.hypot(...velocity.map((v,i)=>v+nodes[33+i]))<.18;
          const offset=rope>1.48&&duck.grab?taxiGripOffset(center,handleAxis,duck.beak):undefined;
          if(offset!==undefined){
            gripOffset=offset;coupled=Number.isFinite(duck.clock)?{flight:now,rider:duck.clock}:undefined;go(4,now);
          }
        }
      }else if(phase===4||phase===5){
        requestedRope=1.55;
        if(!duck||duck.release){passenger='';go(6,now);}
        else if(phase===4){
          // Lift clear before transporting the rider horizontally.
          goal=position[2]<cruise-.18&&age<18?[position[0],position[1],cruise]:[deck[0],deck[1],Math.max(cruise,deck[2]+3)];
          speed=age<2?.12:age<9?.55:1.45;
          if(age>=2&&Math.hypot(deck[0]-position[0],deck[1]-position[1])<.25&&norm(goal,position)<.28)go(5,now);
        }else{
          goal=[deck[0]-nodes[30]-gripOffset*handleAxis[0],deck[1]-nodes[31]-gripOffset*handleAxis[1],deck[2]+duck.beakHeight-nodes[32]];
          speed=.65;
          if(norm(goal,position)<.085&&duck.supported){passenger='';go(6,now);}
        }
      }else if(phase===6){
        goal=[home[0],home[1],cruise];
        if(norm(goal,position)<.28)go(7,now);
      }else if(phase===7){
        goal=above(home,.12);speed=.8;
        if(norm(goal,position)<.025){position.splice(0,3,...goal);velocity.fill(0);go(8,now);}
      }
      const lastPaid=rope;
      rope+=clamp(requestedRope-rope,-dt*1.2,dt*.85);
      const delta=goal.map((x,i)=>x-position[i]),length=Math.hypot(...delta);
      const scale=Math.min(1.5,speed/Math.max(.001,length));
      const dv=delta.map((x,i)=>x*scale-velocity[i]);
      const gain=Math.min(1,(phase===4||phase===5?.8:2.8)*dt/Math.max(1e-8,Math.hypot(...dv)));
      for(let i=0;i<3;i++){velocity[i]+=gain*dv[i];position[i]+=dt*velocity[i];}
      const acceleration=dv.map(value=>value*gain/dt);
      if(rope>0){
        plant.set('previous',nodes);plant.set('elapsed',dt);plant.set('paidLength',rope);plant.set('previousLength',lastPaid);
        plant.set('relativeWind',velocity.map((v,i)=>(wind[i]??0)-v));plant.set('anchorAcceleration',acceleration);
        const attached=(phase===4||phase===5)&&duck;
        plant.set('grasp',attached?1:0);
        if(attached){
          plant.set('jaw',duck.beak.map((x,i)=>x-position[i]+dt*velocity[i]-gripOffset*handleAxis[i]));
          plant.set('jawVelocity',velocity.map((v,i)=>(duck.beakVelocity?.[i]??0)-v));plant.set('gripLimit',duck.capacity??12.7);
        }
        nodes=plant.get('nodes');
      }else nodes.fill(0);
      // Collective thrust for the guided NPC airframe, in rad/s (RDD2Survey hover calibration).
      const target=phase>0&&phase<8?757.353*Math.sqrt(Math.hypot(acceleration[0],acceleration[1],9.80665+acceleration[2]+((phase===4||phase===5)?(duck?.force?.[2]??0)/2:0))/9.80665):0;
      motor+=(-Math.expm1(-dt/.18))*(clamp(target,0,1100)-motor);
      yawRate=0;
      if(lookAt||Math.hypot(velocity[0],velocity[1])>.1){
        const yaw=(lookAt?Math.atan2(lookAt[1]-position[1],lookAt[0]-position[0]):Math.atan2(velocity[1],velocity[0]))-heading;
        yawRate=clamp(Math.atan2(Math.sin(yaw),Math.cos(yaw))/dt,-1.8,1.8);heading+=dt*yawRate;
      }
      // Align the thrust axis with the acceleration commanded in ENU.
      const ax=dv[0]*gain/dt,ay=dv[1]*gain/dt,c=Math.cos(heading),s=Math.sin(heading);
      const blend=-Math.expm1(-dt/.18);
      roll+=blend*(Math.atan2(s*ax-c*ay,9.81)-roll);pitch+=blend*(Math.atan2(c*ax+s*ay,9.81)-pitch);
    }
    return {east:position[0],north:position[1],height:position[2],heading,
      speed:Math.hypot(...velocity),ve:velocity[0],vn:velocity[1],vu:velocity[2],orbit:4,phase,rope,passenger,launched,entered,roll,pitch,yawRate,motor,coupled,nodes,pickup,gripOffset,handleAxis,handleReady,tip:tip(),tipVelocity:velocity.map((v,i)=>v+nodes[33+i]),time};
  };
}
