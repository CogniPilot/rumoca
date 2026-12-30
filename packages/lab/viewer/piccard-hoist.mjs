import {hoistLayout,hoistPort,hoistRider,hoistRotation,hoistTransform} from './generated/scene-projections.mjs';

export const {bridleHeight:hookAbovePiccard}=hoistLayout();

// Owner measurements and carrier poses arrive over separate network channels.
export function measuredPoseInCarrier(T,carrier,lift,motion){
  const pose=lift?.pose,source=lift?.poseCarrier;
  if(!pose||pose.length!==15||!source)return;
  const sampled=Array.isArray(source)?source:[source.x,source.y,source.z,source.yaw,source.heel,source.pitch,
    source.ve,source.vn,source.vu,source.we,source.wn,source.wu];
  const [east,north,height,yaw,heel,pitch]=sampled;
  const q=carrier.quaternion;
  const {qx,qy,qz,qw}=hoistRotation(yaw,heel,pitch,q.x,q.y,q.z,q.w);
  const rotate=(values,i,x=0,y=0,z=0)=>hoistTransform(qx,qy,qz,qw,values[i],values[i+1],values[i+2],x,y,z);
  const arm=rotate(pose,0,east,north,height),linear=rotate(pose,3),spin=rotate(pose,12);
  const forward=rotate(pose,6),up=rotate(pose,9),origin=carrier.position;
  const now=motion&&[motion.ve,motion.vn,motion.vu,motion.we,motion.wn,motion.wu];
  const valid=now&&sampled.length>=12&&now.every(Number.isFinite)&&sampled.slice(6,12).every(Number.isFinite);
  const zero={x:0,y:0,z:0};
  const v=valid?rotate(sampled,6):zero,w=valid?rotate(sampled,9):zero;
  const r=hoistRider(origin.x,origin.y,origin.z,arm.x,arm.y,arm.z,linear.x,linear.y,linear.z,spin.x,spin.y,spin.z,
    ...(valid?now:[0,0,0,0,0,0]),v.x,v.y,v.z,w.x,w.y,w.z);
  return [r.x,r.y,r.z,r.ve,r.vn,r.vu,forward.x,forward.y,forward.z,up.x,up.y,up.z,r.we,r.wn,r.wu];
}

export function applyRiderPose(T,mesh,pose){
  const forward=new T.Vector3().fromArray(pose,6),up=new T.Vector3().fromArray(pose,9);
  const {x,y,z}=hoistPort(forward.x,forward.y,forward.z,up.x,up.y,up.z);
  mesh.position.fromArray(pose);
  mesh.quaternion.setFromRotationMatrix(new T.Matrix4().makeBasis(forward,new T.Vector3(x,y,z),up)).normalize();
}
