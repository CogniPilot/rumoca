import {whalerTrainingPhysics} from './whaler-training-plant.mjs';

import {rollout,TrainingAngle,ShaftMotion,PiccardTracking,PiccardPilot,PiccardPose,PiccardStart,
  DroneStart,DroneObservation,DroneScore,AcroStart,AcroObservation,AcroCommand,AcroScore,
  BasinTracking,BasinPilot,BasinStart,BoatTracking,BoatStart} from './gui-charts.mjs';

// The FMU supplies shaft samples while each displayed lane retains its own history.
function shaftAngles(clockSeconds,rates,visual,outboard=0,thrust=0){
  const priorClock=visual.time??clockSeconds;
  visual.shafts=Array.from(rates,(rpm,i)=>{
    const {speed:priorRpm=rpm,angle:priorAngle=0}=visual.shafts?.[i]??{};
    return ShaftMotion({clockSeconds,priorClock,rpm,priorRpm,priorAngle,outboard,thrust});
  });
  visual.time=clockSeconds;
  return visual.shafts.map(row=>row.angle);
}
function piccard(m,{surge,yaw,heave}){
  const [vx,,vz]=m.get('velocity');
  return PiccardTracking({surge,yaw,heave,vx,vz,yawRate:m.get('yawRate')});
}
function flight(m){
  const [roll,pitch,yaw]=m.get('attitude'),[east,north,climb]=m.get('estimatedVelocity');
  return {roll,pitch,yaw,east,north,climb};
}
function tracking(m,{forward:targetX,left:targetY,up:targetZ}){
  return {...flight(m),targetX,targetY,targetZ};
}
function acro(m,{position:[targetX,targetY,targetZ],yaw:heading},position){
  const [x,y,z]=m.get(position);
  return {...flight(m),x,y,z,targetX,targetY,targetZ,heading};
}
function basin(m,{speed,turn}){
  return BasinTracking({speed,turn,surge:m.get('surge'),sway:m.get('sway'),yawRate:m.get('yawRate'),
    roll:m.get('roll'),rpm:m.get('rpm'),rudder:m.get('rudder')});
}
function drawSeven(draw){
  return {a:draw(),b:draw(),c:draw(),d:draw(),e:draw(),f:draw(),g:draw()};
}

export const submarineTask={
  applicationHint:'Active while you pilot Piccard in auto-level mode.',
  id:'submarine',label:'Piccard submarine',plant:'Wreck_Plant',
  summary:'Track surge, yaw rate and heave with the survey submarine in auto-level mode.',
  featureNames:['Bias','Surge command','Yaw command','Heave command','Surge','Yaw rate','Heave'],
  actionNames:['Surge','Yaw','Heave'],outputs:['position','orientation','velocity','yawRate','propellerRPM'],dt:rollout.dt,ticksPerDecision:rollout.piccardSteps,
  scenario(draw){
    const {surge,yaw,heave,heading,vx,vy,vz,currentE,currentN}=PiccardStart({...drawSeven(draw),h:draw(),i:draw()});
    return {surge,yaw,heave,inputs:{manual:1,manualMode:1,spawnHeading:heading,spawnPosition:[...rollout.piccardSpawn],
      spawnVelocity:[vx,vy,vz],mappedCurrent:[1,currentE,currentN,0]}};
  },
  observe(m,s){const {reward,...features}=piccard(m,s);return Object.values(features);},
  act(m,s,[forward,turn,lift]){m.set('pilot',Object.values(PiccardPilot({forward,turn,lift})));},
  reward:(m,s)=>piccard(m,s).reward,
  rigPose:(m,visual)=>shaftAngles(m.time,m.get('propellerRPM'),visual),
  pose(m){
    const [w,x,y,z]=m.get('orientation');
    return [...m.get('position'),...Object.values(PiccardPose({w,x,y,z}))];
  }
};

export const droneTask={
  applicationHint:'Active while you pilot the RDD2 drone in position mode.',
  id:'drone',label:'RDD2 survey drone',plant:'Rdd2Survey',flightMode:rollout.droneMode,
  summary:'Track body-forward, lateral and climb velocities in wind using the survey drone’s position-mode pilot inputs.',
  featureNames:['Bias','Forward command','Port command','Climb command','Forward speed','Port speed','Climb rate','Roll','Pitch'],
  actionNames:['Forward','Port','Climb'],outputs:['position','attitude','estimatedVelocity','rotorAngle'],dt:rollout.dt,ticksPerDecision:rollout.droneSteps,
  scenario(draw){
    const {forward,left,up,x,y,windE,windN}=DroneStart(drawSeven(draw));
    return {forward,left,up,inputs:{pilot:1,flightMode:rollout.droneMode,origin:[x,y],windENU:[windE,windN,0]}};
  },
  observe:(m,s)=>Object.values(DroneObservation(tracking(m,s))),
  act(m,s,a){m.set('forward',a[0]);m.set('left',a[1]);m.set('climb',a[2]);},
  reward:(m,s)=>DroneScore(tracking(m,s)).reward,
  rigPose:m=>m.get('rotorAngle'),
  pose(m){const [roll,pitch,yaw]=m.get('attitude');return [...m.get('position'),yaw,-pitch,roll];}
};

export const droneAcroTask={
  id:'drone-acro',label:'RDD2 Acro position control',plant:droneTask.plant,viewId:droneTask.id,flightMode:rollout.acroMode,
  applicationHint:'Selects Acro position control on the RDD2.',
  summary:'Learn to hold a position and heading by commanding Acro body rates and adjustments to collective throttle.',
  featureNames:['Bias','Forward error','Port error','Altitude error','Forward speed','Port speed','Climb rate',
    'Roll','Pitch','Heading error','Throttle'],
  actionNames:['Pitch rate','Roll rate','Throttle adjustment','Yaw rate'],
  outputs:['position','attitude','estimatedPosition','estimatedVelocity','throttle','rotorAngle'],
  dt:rollout.dt,ticksPerDecision:rollout.acroSteps,decisionsPerRollout:rollout.acroDecisions,
  scenario(draw){
    const r=AcroStart({...drawSeven(draw),h:draw(),i:draw()});
    return {position:[r.targetX,r.targetY,r.targetZ],yaw:r.yaw,inputs:{pilot:1,flightMode:rollout.acroMode,origin:[r.x,r.y],
      airborneStartAltitude:r.altitude,airborneStartQuaternion:[r.realPart,0,0,r.zPart],windENU:[r.windE,r.windN,0]}};
  },
  observe(m,target){
    return Object.values(AcroObservation({...acro(m,target,'estimatedPosition'),throttle:m.get('throttle')}));
  },
  act(m,target,[pitch,roll,throttle,yaw]){
    for(const [key,value] of Object.entries(AcroCommand({pitch,roll,throttle,yaw})))m.set(key,value);
  },
  reward:(m,target)=>AcroScore(acro(m,target,'position')).reward,
  pose:droneTask.pose,rigPose:droneTask.rigPose
};

export const basinTask={
  id:'onrt',label:'ONRT towing-basin model',plant:'OnrTumblehome',
  summary:'Track forward speed and yaw rate with the scale model’s shaft and rudder in the towing basin.',
  applicationHint:'Active in the towing basin’s free-drive mode.',
  featureNames:['Bias','Speed command','Turn command','Surge','Sway','Yaw rate','Roll','Shaft speed','Rudder'],
  actionNames:['Shaft speed','Rudder'],outputs:['east','north','heave','heading','pitch','roll','surge','sway','yawRate','rpm','rudder','propAngle'],
  dt:rollout.dt,ticksPerDecision:rollout.basinSteps,
  async fixedInputs(){
    const response=await fetch(new URL('./assets/onrt/wake.json',import.meta.url));
    if(!response.ok)throw Error('Cannot load the basin hull geometry');
    const {stations,beamHalf,volume}=await response.json();
    return {stations,beamHalf,bareVolume:volume.slice(0,6)};
  },
  scenario(draw){const {speed,turn,...inputs}=BasinStart(drawSeven(draw));return {speed,turn,inputs};},
  observe(m,s){const {reward,...features}=basin(m,s);return Object.values(features);},
  act(m,s,[throttle,turn]){
    const {shaftDemand,helm}=BasinPilot({throttle,turn});
    m.set('shaftDemand',shaftDemand);m.set('helm',helm);
  },
  reward:(m,s)=>basin(m,s).reward,
  rigPose:m=>[TrainingAngle({degrees:m.get('rudder')}).radians,m.get('propAngle')],
  pose:m=>['east','north','heave','heading','pitch','roll'].map(k=>m.get(k))
};

function poweredBoatTask({yawRate='yawRate',surge,outboard=0,
  driveFeatures=['Shaft speed','Rudder'],...identity}){
  function boat(m,{speed,turn}){
    const [rpm,forward,,steering]=m.get('engine'),[,,,roll,pitch]=m.get('boatPose');
    return BoatTracking({speed,turn,surge:surge?m.get(surge)[0]:forward,
      yawRate:m.get(yawRate),roll,pitch,rpm,steering,outboard});
  }
  return {...identity,
    featureNames:['Bias','Speed command','Turn command','Surge','Yaw rate','Roll','Pitch',...driveFeatures],
    actionNames:['Throttle','Helm'],outputs:['boatPose','engine',yawRate,...(surge?[surge]:[])],dt:rollout.dt,ticksPerDecision:rollout.boatSteps,
    scenario(draw){
      const {speed,turn,...inputs}=BoatStart({a:draw(),b:draw(),c:draw(),d:draw(),e:draw()});
      return {speed,turn,inputs};
    },
    observe(m,s){const {reward,...features}=boat(m,s);return Object.values(features);},
    act(m,s,a){m.set('throttleLever',a[0]);m.set('helmLever',a[1]);},
    reward:(m,s)=>boat(m,s).reward,
    rigPose(m,visual){
      const [rpm,,thrust,steering]=m.get('engine');
      return [steering,...shaftAngles(m.time,[rpm],visual,outboard,thrust)];
    },
    pose(m){const p=m.get('boatPose');return [...p.slice(0,3),p[5],p[4],p[3]];}
  };
}

export const motorboatTask=poweredBoatTask({
  id:'motorboat',label:'Sea Ray Sundancer 320',plant:'OceanMotorboat',
  summary:'Track through-water speed and turning rate with the inboard throttle and rudder.',
  applicationHint:'Active at the cabin cruiser helm.'
});

export const whalerTask=poweredBoatTask({
  id:'whaler',label:'Boston Whaler 190',plant:'BostonWhaler190',
  summary:'Track signed through-water speed and turning rate with the outboard throttle and steering.',
  applicationHint:'Active at the Boston Whaler helm.',
  cpuOnly:true,createCpuPlant:whalerTrainingPhysics,yawRate:'boat.yawRate',surge:'boat.slip',
  outboard:1,driveFeatures:['Engine speed','Outboard angle']
});
