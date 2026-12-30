import {observeBoat,sailingRigFields} from './board/boat.mjs';
import {sailOutputs} from './board/sail-battens.mjs';
import {raceCourses as layout,RacerValue,RacerBlend,RacerPose} from './generated/scene-projections.mjs';

export const racerFrameSize=layout.frameSize;

export function readRacerFrame(model){
  const read=names=>model.getMany(names.map(name=>'boat.'+name));
  const boat={getMany:read,get:name=>model.get('boat.'+name)};
  const [pose,status]=model.getMany(['pose','raceStatus']);
  const rig=read(sailingRigFields),cloth=read(sailOutputs(model,'boat.').vertices);
  const tail=[...rig,...cloth,...read(layout.controls)].flatMap(value=>typeof value==='number'?[value]:Array.from(value));
  return [...pose,...status,...observeBoat(boat),...tail].map(raw=>RacerValue({raw}).value);
}

export function drawRacerFrame(boat,before,after,blend,time,interpolated=new Float64Array(racerFrameSize),forestay,lead=0,mastRotation,showTelltales=true,updateRig=true){
  // Distant boats can update the pose prefix without transferring the whole rig.
  const length=updateRig?interpolated.length:layout.poseSize;
  for(let i=0;i<length;i++)interpolated[i]=RacerBlend({first:before[i],second:after[i],blend}).value;
  const part=span=>interpolated.subarray(span[0],span[1]);
  const state=part(layout.state);
  const [vx,vy,rate]=layout.velocity;
  const pose=RacerPose({x:state[0],y:state[1],previousYaw:before[layout.yaw],yaw:after[layout.yaw],
    vx:after[vx],vy:after[vy],yawRate:after[rate],blend,lead});
  state[0]=pose.east;
  state[1]=pose.north;
  state[2]=pose.heading;
  if(!updateRig){boat.setPose(state);return state;}
  const geometry={forestay,mastRotation,rig:layout.rig.map(part),cloth:layout.cloth.map(part)};
  boat.update(state,part(layout.ballast),part(layout.main),part(layout.jib),part(layout.sag),
    showTelltales?part(layout.tails):null,part(layout.stay),time,geometry);
  return state;
}
