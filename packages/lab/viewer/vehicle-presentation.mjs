import {packSailContact,unpackSailContact,packedSailContactBytes} from './sail-contact-data.mjs';
import {packSailView,unpackSailView,sailViewBytes,sailViewPeriod,sailViewFarPeriod,sailViewNear} from './fleet-sail-view.mjs';
import {sailboatMesh} from './board/boat.mjs';
import {readSailPanels} from './board/sail-battens.mjs';
import {loadInstance} from './fmi3/instance.mjs';
import {createWhaler} from './regatta.mjs';
import {loadVehicleShell} from './vehicle-assets.mjs';

export const packetFloats=232;
const dronePoseFloats=13,whalerPoseFloats=17,whalerPacketKind=4;
const whalerWetIndex=packetFloats;
const sailViewRange=400;

function posePacket(kind,now,object,rotors){
  const packet=new Float32Array(rotors?dronePoseFloats:9);
  packet[0]=kind==='drone'?2:1;
  packet[1]=now/1000;
  object.position.toArray(packet,2);object.quaternion.toArray(packet,5);
  if(rotors)packet.set(rotors,9);
  return packet;
}
function whalerPacket(now,group,state){
  const packet=new Float32Array(whalerPoseFloats);
  packet.set(posePacket('whaler',now,group));
  packet[0]=whalerPacketKind;
  const flags=Number(state.anchorLowered===true)+2*Number(state.bilgeOn===true)+4*Number(state.engineRunning===true);
  packet.set([state.rpm,state.speed,Math.sign(state.thrust),state.steering,state.throttle,flags,
    state.starterRemaining,state.propellerWetFraction??1],9);
  return validWhalerPacket(packet)?packet:undefined;
}
function validWhalerPacket(packet){
  const [kind,stamp,,,,qx,qy,qz,qw,rpm,speed,thrust,steering,throttle,flags,starter,wet]=packet;
  const norm=Math.hypot(qx,qy,qz,qw);
  return kind===whalerPacketKind && stamp>0 && norm>.9 && norm<1.1 &&
    rpm>=0 && rpm<=8000 && speed>=0 && speed<=65 &&
    (thrust===-1 || thrust===0 || thrust===1) && Math.abs(steering)<.56 &&
    Math.abs(throttle)<=1 && Number.isInteger(flags) && flags>=0 && flags<=7 &&
    starter>=0 && starter<=5 && wet>=0 && wet<=1;
}
function validRotorSpeeds(speeds){
  return speeds.length===4&&speeds.every(speed=>Number.isFinite(speed)&&speed>=0&&speed<=1400);
}
function readRigidPresentation(payload,{kind,length,type,contactRig}) {
  const poseBytes=length*Float32Array.BYTES_PER_ELEMENT;
  if(payload.length<poseBytes||!contactRig&&payload.length!==poseBytes)return;
  let sailView,rigContacts;
  if(payload.length>poseBytes){
    const flags=payload[poseBytes];
    if(flags<1||flags>3)return;
    const viewLength=flags&1?sailViewBytes:0,rigLength=flags&2?packedSailContactBytes:0;
    const start=poseBytes+1,end=start+viewLength;
    if(payload.length!==end+rigLength)return;
    if(viewLength){sailView=unpackSailView(payload.subarray(start,end));if(!sailView)return;}
    if(rigLength){rigContacts=unpackSailContact(payload.subarray(end));if(!rigContacts)return;}
  }
  const values=new Float32Array(length);
  const bytes=new DataView(payload.buffer,payload.byteOffset,payload.byteLength);
  for(let i=0;i<length;i++)values[i]=bytes.getFloat32(i*4,true);
  if(!values.every(value=>Number.isFinite(value)&&Math.abs(value)<1e8))return;
  if(kind==='boat'){
    if(values[207]!==Number(Boolean(contactRig))||sailView&&sailView.stamp!==values[215]||
        rigContacts&&rigContacts.stamp!==values[215]*1000)return;
    return {kind,data:values,sailView,rigContacts};
  }
  const norm=Math.hypot(...values.subarray(5,9));
  if(values[0]!==type||norm<.9||norm>1.1)return;
  const rotorSpeeds=kind==='drone'?values.slice(9):undefined;
  if(rotorSpeeds&&!validRotorSpeeds(rotorSpeeds))return;
  if(kind==='whaler'&&!validWhalerPacket(values))return;
  const driveRPM=kind==='sub'?Array.from(values.subarray(9)):undefined;
  if(driveRPM&&!driveRPM.every(value=>Math.abs(value)<=32767))return;
  const data=new Float32Array(packetFloats+Number(kind==='whaler'));
  const offset=kind==='drone'?224:216;
  data[offset]=1;
  data.set(values.subarray(2,9),offset+1);
  if(kind==='motorboat')data.set(values.subarray(9),208);
  if(kind==='whaler'){
    data.set(values.subarray(9,16),208);
    data[whalerWetIndex]=values[16];
  }
  return {kind,data,rotorSpeeds,driveRPM};
}

function captured(packet,position,engine){
  if(!packet)return;
  const bytes=new Uint8Array(packet.length*4),view=new DataView(bytes.buffer);
  for(let i=0;i<packet.length;i++)view.setFloat32(i*4,packet[i],true);
  return {bytes,position,engine};
}

function sailboatSample(now,{s,cat,extra,mastRotation}){
  if(!s)return;
  const packet=new Float32Array(packetFloats);
  packet.set(s.subarray?s.subarray(0,207):s.slice(0,207));
  packet[207]=Number(cat);
  packet.set(extra,208);
  packet[215]=now/1000;
  // Standalone sailboats use the inactive position fields for the mast angle.
  if(Number.isFinite(mastRotation)){packet[217]=mastRotation;packet[218]=1;}
  return captured(packet,[packet[0],packet[1],packet[3]]);
}

function hobieTargets(sample,{s,sailView,localRig},now,{participants,peerFor,history,npc,send,reportShapes}){
  let within=0;
  const shapeTargets=new Set(),rigTargets=new Set();
  const hostNeedsRig=npc.habitat.vessels.some(row=>row.kind==='hobie');
  for(const id of participants){
    const peer=peerFor(id),data=peer?.timeline.latest?.data;
    const range=data?Math.hypot(s[0]-data[0],s[1]-data[1]):0;
    if(range<=sailViewRange){
      within++;
      if(now>=(history.get(id)??-Infinity)){
        shapeTargets.add(id);
        history.set(id,now+(range<=sailViewNear?sailViewPeriod:sailViewFarPeriod));
      }
    }
    if(hostNeedsRig&&id===npc.owner||!data||peer.awaitingPose||peer.timeline.age(now)>650||peer.cat&&range<=80)
      rigTargets.add(id);
  }

  const shape=shapeTargets.size?sailView?.():undefined;
  const shapeBytes=shape&&packSailView(now/1000,shape.rig,shape.cloth);
  const rig=rigTargets.size?localRig?.():undefined;
  const rigBytes=rig&&packSailContact(now/1000,rig);
  const {bytes}=sample;
  if(!shapeBytes&&!rigBytes)send(bytes);
  else{
    const variants=new Map([[0,bytes]]);
    for(const target of participants){
      const shape=shapeTargets.has(target)?shapeBytes:undefined;
      const contact=rigTargets.has(target)?rigBytes:undefined;
      const flags=Number(!!shape)+2*Number(!!contact);
      let payload=variants.get(flags);
      if(!payload){
        const shapeLength=shape?.length??0;
        payload=new Uint8Array(bytes.length+1+shapeLength+(contact?.length??0));
        payload.set(bytes);payload[bytes.length]=flags;
        if(shape)payload.set(shape,bytes.length+1);
        if(contact)payload.set(contact,bytes.length+1+shapeLength);
        variants.set(flags,payload);
      }
      send(payload,target);
    }
  }
  reportShapes(within);
}

const ordinaryTargets=(sample,_snapshot,_now,{send})=>send(sample.bytes);

function rigidPresentation(definition,capture,sendState=ordinaryTargets){
  const {length,contactRig}=definition;
  return {
    schema:{
      revision:1,maxBytes:length*4+(contactRig?1+sailViewBytes+packedSailContactBytes:0),
      read:payload=>readRigidPresentation(payload,definition)
    },
    capture,sendState,
    createReplica({id,acceptVehicle,renderVehicle,disposeVehicle}){
      return {
        accept:(record,arrival)=>acceptVehicle(id,record,arrival),
        render:(now,view)=>renderVehicle(id,now,view),
        dispose:()=>disposeVehicle(id),
        keepOnDeparture:true
      };
    },
  };
}

const createHobieMesh=(T,panels)=>sailboatMesh(T,true,undefined,panels);
let hobieSailPanels;
export const hobiePresentation={
  ...rigidPresentation({kind:'boat',length:packetFloats,contactRig:true},sailboatSample,hobieTargets),
  createBoatMesh:createHobieMesh,
  async prepareSailMesh({launchBoat}){
    hobieSailPanels??=loadInstance(launchBoat,{windEast:0,windNorth:8}).then(model=>{
      try{return readSailPanels(model);}finally{model.close();}
    });
    const panels=await hobieSailPanels;
    if(panels)return T=>createHobieMesh(T,panels);
  },
};
export const sloopPresentation={
  ...rigidPresentation({kind:'boat',length:packetFloats},sailboatSample),
  createBoatMesh:T=>sailboatMesh(T),
};
export const dronePresentation={
  ...rigidPresentation({kind:'drone',length:dronePoseFloats,type:2},(now,{drone,aircraft})=>{
    if(!drone)return;
    const speeds=aircraft?.rotorSpeeds;
    const packet=posePacket('drone',now,drone,speeds&&validRotorSpeeds(speeds)?speeds:[0,0,0,0]);
    return captured(packet,packet.subarray(2,5));
  }),
  bindRotors:group=>Array.from({length:4},(_,i)=>group.getObjectByName('RDD2 rotor '+i)),
};
export const subPresentation=rigidPresentation({kind:'sub',length:15,type:1},(now,{sub,subRPM})=>{
  if(!sub)return;
  const packet=new Float32Array(15);
  packet.set(posePacket('sub',now,sub));
  if(subRPM?.length===6&&subRPM.every(Number.isFinite))
    packet.set(Array.from(subRPM,rpm=>Math.max(-32767,Math.min(32767,Math.round(rpm)))),9);
  return captured(packet,packet.subarray(2,5));
});
export const motorboatPresentation=rigidPresentation({kind:'motorboat',length:15,type:3},(now,{motor,motorState})=>{
  if(!motor)return;
  const packet=new Float32Array(15);
  packet.set(posePacket('motorboat',now,motor));
  packet[0]=3;
  packet.set(motorState.slice(0,6),9);
  return captured(packet,packet.subarray(2,5),motorState.slice(6));
});
let whalerReady=false,loadingWhaler,retryWhalerAt=0;
function drawWhalerPeer({T,scene,peer,p,d,f,now,interpolateRigidPose}){
  if(!whalerReady){
    if(!loadingWhaler&&now>=retryWhalerAt){
      loadingWhaler=Promise.resolve(loadVehicleShell(peer.vehicle.asset))
        .then(()=>{whalerReady=true;})
        .catch(error=>{retryWhalerAt=performance.now()+10000;console.warn('Remote Whaler mesh',error);})
        .finally(()=>{loadingWhaler=null;});
    }
    return;
  }
  if(!peer.modelView){
    peer.modelView=createWhaler(T,scene);
    peer.modelView.group.traverse(node=>{node.layers.disable(0);node.layers.enable(1);});
  }
  const boat=peer.modelView;
  interpolateRigidPose(boat.group.position,boat.group.quaternion,peer.target,peer.rotation,216,p,d,f);
  const fresh=peer.leftAt===undefined&&!peer.awaitingPose&&peer.timeline.age(now)<=650;
  const dt=fresh?Math.max(0,Math.min(.12,(now-(peer.modelFrameAt??now))/1000)):0;
  peer.modelFrameAt=now;
  const blend=Math.min(1,f),value=index=>p[index]+blend*(d[index]-p[index]);
  const sample=blend===1?d:p;
  const flags=sample[213];
  boat.throttle=value(212);
  boat.engineRunning=Boolean(flags&4);
  boat.starterRemaining=value(214);
  boat.propellerWetFraction=value(whalerWetIndex);
  boat.draw([value(208),value(209),sample[210],value(211)],dt,boat.throttle,Boolean(flags&1),Boolean(flags&2));
  if(fresh)return boat;
}

export const whalerPresentation={
  ...rigidPresentation({kind:'whaler',length:whalerPoseFloats,type:whalerPacketKind},(now,{engineBoat,engineBoatState})=>{
    if(!engineBoat||!engineBoatState)return;
    const packet=whalerPacket(now,engineBoat,engineBoatState);
    if(packet)return captured(packet,packet.subarray(2,5));
  }),
  drawEnginePeer:drawWhalerPeer,
};
