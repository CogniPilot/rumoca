import {rollout,SharkStart,GullStart,MantaStart,GullTracking,GullScore,
  SwimObservation,SwimScore,MantaTracking,FinCommand} from './gui-charts.mjs';
import {entityViews} from './generated/scene-projections.mjs';

function drawEight(draw){
  return {a:draw(),b:draw(),c:draw(),d:draw(),e:draw(),f:draw(),g:draw(),h:draw()};
}
function gull(m,{climb,bank,speed}){
  const [roll,rollRate,pitch]=m.get('memory');
  return {climb,bank,speed,roll,rollRate,pitch,vertical:m.get('x')[5],air:m.get('surfaceMotion')[1]};
}
function manta(m,{speed,turn,pitch,roll,current:[currentE,currentN]}){
  const x=m.get('state');
  const {speed:forward}=MantaTracking({east:x[3],north:x[4],currentE,currentN,heading:x[6]});
  return {speed,turn,pitch,roll,forward,yawRate:x[9],elevation:x[7],bank:x[8],pitchRate:x[10],rollRate:x[11],phase:x[12]};
}

export const sharkTask={
  applicationHint:'Active while you pilot the shark in ordinary cruise as the wildlife host.',
  id:'shark',label:'Great white shark',plant:'HarborTrafficOpenWater',
  summary:'Tune the deployed cruise controller against speed, turn, pitch and bank commands in changing currents.',
  featureNames:['Cruise coefficient'],actionNames:['Tail amplitude','Speed feedback','Hinge damping','Caudal feather','Tail steering','Pitch feedback','Pitch trim','Roll feedback','Stroke frequency','Cadence gain'],
  outputs:['state','fish','sharkTrunkFlex','sharkFin','whiteShark.portAngle','whiteShark.starboardAngle','sharkBankState','whiteShark.trackingReward'],optionalOutputs:['sharkForebody'],dt:rollout.dt,ticksPerDecision:rollout.sharkSteps,
  // The FMU uses these ten unbounded coefficients to compute four bounded fin
  // and tail actions on every physics step from its instantaneous observations.
  linear:true,
  async pretrained(){
    const reply=await fetch(new URL('./assets/shark-policy.json',import.meta.url),{cache:'no-cache'});
    if(!reply.ok)throw Error('Cannot load the deployed shark policy');
    return (await reply.json()).weights.map(value=>[value]);
  },
  scenario(draw){
    const r=SharkStart({...drawEight(draw),i:draw(),j:draw(),k:draw()});
    return {inputs:{
      initialState:[...rollout.sharkSpawn,r.heading,0,0,0,0],
      initialFish:[r.forward,0,r.pitch,0,r.yaw,0,0,0,0,r.roll],
      sharkPilot:[1,r.trim,r.thrust,-1],sharkTurn:r.sharkTurn,sharkBank:r.sharkBank,
      currentVelocity:[r.currentE,r.currentN],sharkDirect:2
    }};
  },
  observe:()=>[1],act:(m,s,a)=>m.set('sharkPolicyWeights',a),
  reward:m=>m.get('whiteShark.trackingReward'),
  rigPose(m){const fish=m.get('fish');return [m.get('sharkTrunkFlex'),fish[5],fish[7],m.get('whiteShark.portAngle'),m.get('whiteShark.starboardAngle'),m.has?.('sharkForebody')?m.get('sharkForebody')[0]:0];},
  pose(m){const state=m.get('state');return [...state.slice(9,13),m.get('fish')[2],m.get('sharkBankState')[0]];}
};

export const gullTask={
  applicationHint:'Active while you pilot an airborne gull as the wildlife host.',
  id:'gull',label:'Herring gull',plant:'HerringGull',
  summary:'Track climb rate, bank and airspeed by choosing pitch, bank and flap commands.',
  featureNames:['Bias','Climb command','Bank command','Airspeed command','Vertical speed','Bank','Roll rate','Pitch','Airspeed'],
  actionNames:['Climb','Bank','Flap or glide'],outputs:['x','memory','surfaceMotion','power','wings','joints','tailState','paddleState','webSpread'],dt:rollout.dt,ticksPerDecision:rollout.gullSteps,
  scenario(draw){
    const r=GullStart({...drawEight(draw),i:draw()});
    return {climb:r.climb,bank:r.bank,speed:r.speed,inputs:{wind:[r.windE,r.windN],seaLevel:0,
      startState:[...rollout.gullSpawn,r.heading,r.airspeed,r.vertical,r.phase,rollout.gullStroke],pilot:[...rollout.gullPilot]}};
  },
  observe:(m,s)=>Object.values(GullTracking(gull(m,s))),
  act:(m,s,a)=>m.set('pilot',[1,...a]),
  reward:(m,s)=>GullScore({...gull(m,s),power:m.get('power')}).reward,
  rigPose(m){return [...m.get('x').slice(4,8),...m.get('wings'),...m.get('memory'),...m.get('surfaceMotion'),...m.get('joints').slice(0,6),...m.get('paddleState').slice(1),...m.get('webSpread'),...m.get('tailState')];},
  pose(m){const x=m.get('x'),att=m.get('memory');return [...x.slice(0,4),att[2],att[0]];}
};

export const mantaTask={
  applicationHint:'Active while you pilot the manta in ordinary cruise as the wildlife host.',
  id:'manta',label:'Manta ray',plant:'MantaRayOpenWater',
  summary:'Learn bilateral pectoral stroke cadence, amplitude and twist for commanded swimming speed and attitude.',
  featureNames:['Bias','Speed command','Yaw command','Pitch command','Roll command','Forward speed','Yaw rate','Pitch','Roll','Pitch rate','Roll rate','Stroke sine','Stroke cosine'],
  actionNames:['Cadence','Amplitude','Camber','Twist','Asymmetric stroke'],outputs:['state','musclePower','wingJoints'],dt:rollout.dt,ticksPerDecision:rollout.mantaSteps,
  scenario(draw){
    const r=MantaStart(drawEight(draw)),current=[r.currentE,r.currentN,0];
    return {speed:r.speed,turn:r.turn,pitch:r.pitch,roll:r.roll,current,
      inputs:{initialState:[...rollout.mantaSpawn,r.east,r.north,0,r.heading,0,0,0,0,0,r.phase,...rollout.mantaActuation],
        currentVelocity:current,bedHeight:rollout.mantaBed,directDrive:1}};
  },
  observe:(m,s)=>Object.values(SwimObservation(manta(m,s))),
  act(m,s,[rate,sizeCommand,...rest]){
    const {cadence,amplitude}=FinCommand({rate,sizeCommand});
    m.set('finActions',[cadence,amplitude,...rest]);
  },
  reward:(m,s)=>SwimScore({...manta(m,s),power:m.get('musclePower')}).reward,
  directInput:'directDrive',
  target({pilot:[,turn,pitch,effort,roll],currentVelocity}){
    return {speed:3.5*Math.max(0,effort),turn,pitch:.5*pitch,roll:.6*roll,current:currentVelocity};
  },
  rigPose:m=>m.get('wingJoints').slice(0,2),
  pose(m){const x=m.get('state');return [...x.slice(0,3),...x.slice(6,9)];}
};

function swimmerTask(id){
  const {training,settings:{label,restartInput}}=entityViews[id],cfg=training.settings;
  const {plant,applicationHint,summary,featureNames,actionNames,ticksPerDecision,directInput}=cfg;
  const named=(fields,values)=>Object.fromEntries(fields.map((key,i)=>[key,values[i]]));
  const select=(fields,values)=>fields.map(key=>values[key]);
  function frame(m){
    const state=named(cfg.stateFields,m.get(cfg.stateOutput));
    return Object.assign(state,training.tracking({...state,clockSeconds:m.time}));
  }
  return {
    id,label,plant,applicationHint,summary,featureNames,actionNames,ticksPerDecision,directInput,
    outputs:[cfg.stateOutput,cfg.powerOutput],dt:rollout.dt,
    scenario(draw){
      const r=training.start(Object.fromEntries(cfg.draws.map(key=>[key,draw()])));
      return {speed:r.speed,turn:r.turn,pitch:r.pitch,roll:r.roll,inputs:{
        [restartInput]:select(cfg.stateFields,r),[cfg.currentInput]:[r.currentE,r.currentN],
        [cfg.pilotInput]:[...cfg.pilot],[directInput]:1}};
    },
    target(inputs){
      return training.target({...named(cfg.pilotFields,inputs[cfg.pilotInput]),
        turnInput:inputs[cfg.turnInput],bankInput:inputs[cfg.bankInput]});
    },
    observe:(m,s)=>Object.values(training.observation({...frame(m),...s})),
    act:(m,s,a)=>m.set(cfg.actionInput,a),
    reward:(m,s)=>training.score({...frame(m),...s,power:m.get(cfg.powerOutput)}).reward,
    rigPose:m=>select(cfg.rigFields,frame(m)),
    pose:m=>select(cfg.poseFields,frame(m))
  };
}

export const swimmerTasks=Object.values(entityViews)
  .filter(view=>view.training?.settings.rigChannels)
  .map(view=>swimmerTask(view.settings.kind));
