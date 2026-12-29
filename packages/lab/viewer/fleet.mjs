import {fleetProtocol} from './fleet-protocol.mjs';
import {skyModes} from './weather-model.mjs';
import {duckChoirRadio} from './microduck-chorale.mjs';
import {addSpawnedModel} from './model-spawn.mjs';
import {fleetLifts,seatRider} from './stern-lift.mjs';
import {measuredPoseInCarrier} from './piccard-hoist.mjs';
import {showInLowWaterCapture} from './render-layers.mjs';
import {deckPose,deckPlanarRates,deckTwist} from './generated/earth-materials.mjs';
import {cabinCruiser} from './motorboat.mjs';
import {fleetRepositoryModels} from './fleet-repository-models.mjs';
import {npcRoom} from './npc-room.mjs';
import {joinFleetRoom} from './fleet-room.mjs';
// Snapshot transport only. Each boat owns its local Rumoca FMU.
import {PeerTimeline,ReceiveDeadline} from './fleet-timeline.mjs';
import {packStateFrame,readStateFrame,stateAction} from './fleet-state.mjs';
import {PeerMotionStats,motionStatsEnabled} from './fleet-motion-stats.mjs';
import {fleetFinishes} from './lap-board.mjs';
import {playerDisplayName,storedPlayerName} from './fleet-name.mjs';
import {fleetNumbers} from './fleet-numbers.mjs';
import {FleetSeaClock} from './fleet-sea-clock.mjs';
import {loadVehicleShell,vehicleShell} from './vehicle-assets.mjs';
import {classicBuoyFrameSize,raceBuoyFrameSize,raceCourseFrame,raceCourseFrameSize} from './regatta.mjs';
import {vehicleCatalog,vehicleForRole} from './vehicle-catalog.mjs';
import {fleetNetwork,fleetTurnLoader,suggestFleetRelays} from './fleet-network.mjs';
import {sailContactSlots,drawSailContact,sailCollisionRank} from './sail-contact-data.mjs';
import {blendSailView,sailViewPeriod,sailViewFarPeriod} from './fleet-sail-view.mjs';
import {mpDebug,mpLog,mpPoseLog} from './fleet-debug.mjs';
import {readRaceLeg} from './race-panel.mjs';
const channels=4;
const visiblePeerLimit=9;
const raceLegFormat=1;
const reconnectGrace=5000,posePeriod=100,anchorPeriod=200;
// Deployed copies use this wire identifier to discover the same rooms.
const fleetAppId='pelagic-sailing-v1';

function receivedRotorSpeeds(peer,now,limit){
  const exact=peer.rotorSpeedSample;
  if(exact&&now-exact.received<limit)return exact.speeds;
  return null;
}
function spinPeerRotors(peer,now,speeds){
  const dt=Math.min(.12,Math.max(0,(now-(peer.lastRotorDraw??now))*.001));
  peer.lastRotorDraw=now;
  if(!speeds||!peer.rotors)return;
  peer.rotors.forEach((rotor,i)=>{
    // A visible spin at display refresh rates. Sound and airflow use the
    // unscaled physics rotor speed.
    if(rotor)rotor.rotation.z=(rotor.rotation.z+(i%2?-1:1)*Math.min(27,speeds[i])*dt)%(2*Math.PI);
  });
}
function interpolateRigidPose(position,quaternion,target,endRotation,offset,p,d,f){
  const old=p[offset]===1?p:d;
  position.fromArray(old,offset+1).lerp(target.fromArray(d,offset+1),f);
  quaternion.fromArray(old,offset+4).normalize().slerp(endRotation.fromArray(d,offset+4).normalize(),f);
}
function drawGhost(T,scene,peer,kind,template,offset,p,d,f){
  if(!template||d[offset]!==1){if(peer[kind])peer[kind].visible=false;return;}
  if(!peer[kind]){
    const ghost=template.clone(true);
    const lights=[];
    if(kind==='sub')peer.surveyLamps=[];
    ghost.traverse(o=>{
      o.layers.set(1);
      if(kind==='sub'&&o.isMesh)showInLowWaterCapture(o);
      if(kind==='sub'&&o.isSpotLight&&['Survey lamp','Starboard survey lamp'].includes(o.name)){
        o.target=ghost.getObjectByName(o.name+' target');
        peer.surveyLamps.push({light:o,lens:ghost.getObjectByName(o.name+' lens')});
      }else if(o.isLight)lights.push(o);
    });
    if(kind==='drone')peer.rotors=peer.vehicle.presentation.bindRotors?.(ghost);
    lights.forEach(o=>o.removeFromParent());
    addSpawnedModel(scene,ghost);peer[kind]=ghost;
  }
  const ghost=peer[kind];ghost.visible=true;
  interpolateRigidPose(ghost.position,ghost.quaternion,peer.target,peer.rotation,offset,p,d,f);
}
export function fleet(T,scene,roomName,status,weather,crew,laps,onImagingHit,chat,onFinish,onKicked,onPresentationEffect){
  let remoteAirframe,loadingAirframe,remoteSub,loadingSub,retrySubAt=0,retryAirframeAt=0;
  const duckRadio=duckChoirRadio();
  let selfId,room,action,participants=new Set();
  let nextPoseAt=-Infinity,lastPoseSent,poseCount=0,missedPoseSlots=0;
  const poseLateness=[];
  let localAnchor,localPosePosition;
  let kickPending=false,roomClosing;
  let sharedCourse,nextCourseSend=-Infinity;
  function reportKick(){
    if(!kickPending||!onKicked)return;
    kickPending=false;
    onKicked();
  }
  let lastPoseTime,lastPoseKind;
  let lastEngineStatus,lastStarterActive,nextEngineStatusAt=-Infinity;
  let connectionIssue='',unanswered=false,beforeUnanswered='',turnLoads=false;
  // The unanswered message, with a TURN provider set and without one.
  const unansweredText=['Peer found · Connection failed. Retrying…','Peer found · Direct connection failed. Add a TURN provider in Network settings.'];
  let waitingForPrivateHost=false;
  const failedPeers=new Map();
  let resetChannel,resetHandler,pendingReset,lastReset;
  let resetSequence=0;
  function setResetHandler(handler){
    resetHandler=handler;
    if(handler&&pendingReset!==undefined){
      const slot=pendingReset;
      pendingReset=undefined;
      queueMicrotask(()=>resetHandler===handler&&handler(slot));
    }
  }
  function resetFleet(){
    if(!resetChannel||!npc.host)return undefined;
    const sequence=++resetSequence;
    const order=[selfId,...participants].sort();
    const sent=Promise.allSettled(order.map((id,slot)=>id===selfId?undefined:
      resetChannel.send([sequence,slot],{target:id})));
    return {slot:order.indexOf(selfId),sent};
  }
  const npc=npcRoom();
  const repositoryModels=fleetRepositoryModels(T,scene,npc,()=>participants.size>0,id=>participants.has(id));
  let leaderboardHost;
  function clearLeaderboard(){
    if(!lapChannel||!npc.host||!laps)return;
    const epoch=Math.max(Date.now(),(npc.habitat.leaderboardEpoch??0)+1,laps.roomEpoch+1);
    if(npc.setLeaderboardEpoch(epoch))laps.setRoomEpoch(epoch);
  }
  function syncLeaderboard(){
    if(!lapChannel||!laps)return;
    if(leaderboardHost!==npc.host){
      leaderboardHost=npc.host;
      laps.setClearHandler(npc.host?clearLeaderboard:null);
    }
    const epoch=npc.habitat.leaderboardEpoch??0;
    if(npc.host&&laps.roomEpoch>epoch)npc.setLeaderboardEpoch(laps.roomEpoch);
    else if(epoch>laps.roomEpoch)laps.setRoomEpoch(epoch,npc.host?undefined:npc.owner);
  }
  function connectLeaderboard(){
    leaderboardHost=undefined;
    laps?.connect(lapChannel,roomName,id=>participants.has(id),()=>npc.host);
    syncLeaderboard();
  }
  const offlineNumbers=fleetNumbers(String(Math.random()),['you']);
  let numbers=offlineNumbers;
  const fleetNumber=id=>numbers.get(id??(room?selfId:'you'));
  const peerNames=new Map(),playerPositions=new Map(),remotePresentations=new Map();
  if(mpDebug)globalThis.oceanRemotePresentations=remotePresentations;
  let nextLocalPresentationAt=-Infinity;
  const statePeers=new Map();
  let stateFormatIssue='';
  let playerModel,playerSampleAt,playerGeneration=0,playerSequence=0;
  const acceptedPlayers=new Map();
  function publishPlayerState(model,payload,sampledAt,target){
    const schema=vehicleCatalog[model]?.presentation?.schema;
    if(!schema||!payload)return;
    if(model!==playerModel){
      playerGeneration++;playerSequence=0;playerModel=model;playerSampleAt=undefined;
    }
    if(sampledAt!==playerSampleAt){playerSequence++;playerSampleAt=sampledAt;}
    const record={entity:'player',model,revision:schema.revision,generation:playerGeneration,
      sequence:playerSequence,sampledAt,payload};
    const frame=packStateFrame([record]);
    if(frame){
      mpPoseLog('send',selfId,record);
      action.send(frame,{target}).catch(()=>{});
    }
  }
  function removePresentation(id){
    const replica=remotePresentations.get(id);
    remotePresentations.delete(id);
    replica?.dispose();
  }
  let localName=storedPlayerName(),nameChannel,positionChannel,lastPositionSend=-Infinity;
  const playerName=id=>((id===undefined||id===selfId)?localName:peerNames.get(id))||numberedName('Player',fleetNumber(id));
  function setPlayerName(value){
    const name=playerDisplayName(value);
    if(name===undefined||name===localName)return;
    localName=name;
    if(participants.size)nameChannel?.send(name).catch(()=>{});
    report();
  }
  const npcName=id=>numberedName('NPC',fleetNumber(id));
  function numberedName(role,number){return Number.isInteger(number)?role+' #'+number:role;}
  const finishes=fleetFinishes();
  let finishChannel;
  function recordFinish(heat,at,npcNumber){
    if(npcNumber&&room&&!npc.host)return;
    if(!room||npc.host)finishes.propose(heat,at,npcNumber?'npc-'+npcNumber:selfId??'you',
      npcNumber?npcName('npc-'+npcNumber):playerName(),performance.now());
    else finishChannel.send(['crossed',heat,at],{target:npc.owner}).catch(()=>{});
  }
  function tickFinishes(now){
    if(room&&!npc.host)return;
    finishes.settle(now,room&&participants.size?1100:0,(heat,at,name)=>{
      onFinish?.();
      if(room&&participants.size)finishChannel.send(['winner',heat,at,name]).catch(()=>{});
    });
  }
  const lifts=fleetLifts();
  const peers=new Map();
  if(mpDebug)globalThis.oceanFleetPeers=peers;
  const lamps=[],cruisers=[],engineBoats=[],drones=[],submarines=[],lampStates=new Map();
  let starterChannel,engineChannel,encounterChannel,encounter,lastEncounterSend=-Infinity;
  function sendEncounter(now,snapshot){
    if(!room||!npc.host||!participants.size||now-lastEncounterSend<85)return;
    lastEncounterSend=now;
    encounterChannel.send(snapshot.map(row=>Array.from(row))).catch(()=>{});
  }
  function receiveEncounter(now){
    return encounter&&encounter.owner===npc.owner&&now-encounter.at<2000?encounter.rows:undefined;
  }
  const starters=new Map(),engineStates=new Map();
  // Peers that have announced they read the sail shape. The transport keeps every packet of an action
  // the receiver has not registered, so a shape is sent to no one else.
  // Each is sent the next shape when its own time comes: often when close, seldom when far.
  const sailViewPeers=new Map();
  // Where each player stands in the race. A player sends it once a second to those who announce that they read it.
  const raceLegPeers=new Set(),raceLegs=new Map();
  // A peer's first report proves that it has our announcement (and that it reads reports). Until then the announcement
  // is sent again once a second, at most `raceLegAnnouncements` times (an older client keeps every one it is sent), so
  // one lost message cannot leave two players blind to each other.
  const raceLegHeard=new Set(),raceLegAsked=new Map(),raceLegAnnouncements=8;
  let raceLegChannel,raceLegProtocol,ourRaceLeg=null,lastRaceLegSend=-Infinity,raceLegTargets;
  let sailViewTargets;
  let lampChannel,sentLamp,imagingChannel,imagingSequence=0;
  function rememberRotorSpeeds(peer,time,speeds,received){
    if(time>(peer.rotorSpeedSample?.time??0))peer.rotorSpeedSample={time,received,speeds};
  }
  const imagingSource=new T.Vector3();
  function imagingHit(range,position){
    if(room&&participants.size)imagingChannel.send([++imagingSequence,range,...position.toArray()]).catch(()=>{});
  }

  let trafficChanged=false,boatCount=0;
  let roster=new Map();
  let seaClock,clockChannel,clockPauseChannel,lastClockSend=-Infinity,retainedOffset=0,clockPaused=false,publishedClockPause;
  let shownHost,chatChannel,lapChannel,penaltyChannel,ourPenalty=0,lastPenaltySend=-Infinity;
  const penalties=new Map();
  const controlPolicies=new Map();
  let policyChannel,ourPolicy,lastPolicySend=-Infinity;
  let weatherChannel,weatherRows,weatherChanged=false,lastWeatherSend=-Infinity;
  const weatherValid={
    wind:v=>Number.isFinite(v)&&v>=0&&v<=12.86,
    bearing:v=>Number.isFinite(v)&&Math.abs(v)<=Math.PI*2,
    sea:v=>['0','.45','1.1','1.5'].includes(v),
    sky:v=>skyModes.includes(v),
    storm:v=>typeof v==='boolean'
  };
  function changeWeather(key,value){
    if(!room||!npc.host||!weatherRows||!weatherValid[key](value)||weatherRows[key][2]===value)return;
    const revision=Math.max(0,weatherRows[key][0])+1;
    weatherRows[key]=[revision,selfId,value];
    weatherChanged=true;
  }
  const gustReports=new Map();
  const anchor=new Float64Array(5);
  let appliedReport,gustChannel,lastGustSend=-Infinity;
  const wakeRows=new Float64Array(4*38),wakeSlots=Array(4).fill(null);
  let wakeChannel,wakeSequence=0,lastWakeStamp=-Infinity;
  const wakeOptOut=new Set();
  let acceptsWakes=true,wakePreference;
  function setWakeReception(enabled){
    if(enabled===acceptsWakes)return;
    acceptsWakes=enabled;
    if(!enabled)for(const entry of wakeSlots)if(entry)clearWake(entry.id);
    if(room && participants.size)wakePreference.send(Number(enabled)).catch(()=>{});
  }
  function clearWake(id){
    const slot=wakeSlots.findIndex(entry=>entry?.id===id);
    if(slot<0)return;
    wakeSlots[slot]=null;wakeRows.fill(0,slot*38,(slot+1)*38);
  }
  function receiveWake(packet,id){
    if(!['boat','motorboat'].includes(peers.get(id)?.kind)||!(packet instanceof Uint8Array)||packet.byteLength!==37*4)return;
    const data=new Float32Array(packet.slice().buffer);
    if(!data.every(Number.isFinite)||data[0]<0)return;
    for(let i=1;i<data.length;i+=3){
      if(Math.abs(data[i])>1e7||Math.abs(data[i+1])>1e7||data[i+2]<0||data[i+2]>5)return;
    }
    let slot=wakeSlots.findIndex(entry=>entry?.id===id);
    if(slot<0){
      slot=wakeSlots.indexOf(null);if(slot<0)return;
      wakeSlots[slot]={id,stamp:-1,seen:0};
      wakeRows[slot*38]=++wakeSequence;
    }
    const entry=wakeSlots[slot];
    if(data[0]<=entry.stamp)return;
    wakeRows.set(data,slot*38+1);entry.stamp=data[0];entry.seen=performance.now();
  }
  function wakeSources(now,source,stamp){
    for(const entry of wakeSlots)if(entry&&now-entry.seen>1000)clearWake(entry.id);
    if(room&&participants.size>wakeOptOut.size&&source&&stamp!==lastWakeStamp){
      const packet=new Float32Array(37);
      packet[0]=now/1000;packet.set(source,1);
      const bytes=new Uint8Array(packet.buffer);
      if(!wakeOptOut.size)wakeChannel.send(bytes).catch(()=>{});
      else for(const id of participants)if(!wakeOptOut.has(id))wakeChannel.send(bytes,{target:id}).catch(()=>{});
      lastWakeStamp=stamp;
    }
    return wakeRows;
  }
  async function sendChat(message){
    const active=chatChannel;
    if(!active)return false;
    if(!participants.size){room?.recover(0);return false;}
    try{
      await active.send(message);
    }catch{return false;}
    return active===chatChannel;
  }
  function report(){
    const ids=room?[selfId,...participants].sort():[];
    numbers=room?fleetNumbers(roomName,ids):offlineNumbers;
    roster=new Map(ids.map(id=>[id,playerName(id)]));
    for(const peer of peers.values())if(peer.cat)peer.mesh?.setSailNumber(fleetNumber(peer.id));
    if(!status)return;
    const partial=failedPeers.size?' · '+failedPeers.size+
      (failedPeers.size===1?' peer connection failed':' peer connections failed'):'';
    const history=room?.historyConflict?' · Separate room histories detected':'';
    const protocolWarning=document.getElementById('fleetProtocolWarning');
    protocolWarning.hidden=!stateFormatIssue;
    protocolWarning.textContent=stateFormatIssue;
    const stateFormat=stateFormatIssue?' · '+stateFormatIssue:'';
    status.textContent=room?roomName+' · '+roster.get(selfId)+' · '+roster.size+' online'+(npc.host?' · Host':'')+
      (roster.size===1?' · '+(connectionIssue||(waitingForPrivateHost?'Waiting for host · Check the password if nobody joins':'Waiting for peers')):partial)+history+stateFormat:'Offline';
    for(const id of ['wind','sky','storm','seaState']){
      const el=document.getElementById(id);
      el.disabled=Boolean(room&&!npc.host);
      el.title=el.disabled?'The room host controls the weather':'';
    }
    chat?.connected(room?roomName:null,participants.size,room?connectionIssue:'');
    crew.hidden=!room;
    if(!room)crew.open=false;
    const list=crew.querySelector('ul');
    list.replaceChildren();
    for(const [id,name] of roster){
      const entry=document.createElement('li');
      entry.textContent=name+(id===selfId?' (you)':'')+(id===npc.owner?' · Host':'');
      list.append(entry);
    }
  }
  function discardPeerBoat(peer){
    if(!peer.mesh)return;
    peer.mesh.group.removeFromParent();
    const geometries=new Set(),materials=new Set(),textures=new Set();
    peer.mesh.group.traverse(o=>{if(o.userData.sharedVehicleAsset)return;if(o.geometry)geometries.add(o.geometry);if(o.material)materials.add(o.material);});
    for(const m of materials){if(m.map&&!m.map.userData.sharedSubsea)textures.add(m.map);m.dispose();}
    for(const item of [...textures,...geometries])item.dispose();
  }
  function showPeerBoat(id,peer,mesh){
    const previous=peer.mesh?.group;
    const shown=previous?.visible??false;
    discardPeerBoat(peer);
    peer.mesh=mesh;peer.rigFrame=undefined;
    if(peer.cat)mesh.setSailNumber(fleetNumber(id));
    mesh.group.traverse(o=>{o.layers.disable(0);o.layers.enable(1);});
    mesh.group.visible=shown;
    addSpawnedModel(scene,mesh.group,{replaces:previous});
  }
  // A boat that sends its mast and sail shape is redrawn with sails cut in the model's own panels,
  // which that shape is given in. Until then, and for a client that sends none, it keeps the mesh
  // that is drawn from the pose alone.
  async function cutPeerSails(id,peer){
    const {prepareSailMesh}=peer.vehicle.presentation;
    if(!prepareSailMesh||peer.sailPanels||peer.cuttingSails||!peer.mesh)return;
    peer.cuttingSails=true;
    try{
      const createMesh=await prepareSailMesh(peer.vehicle);
      if(peers.get(id)!==peer||!peer.mesh||!createMesh)return;
      showPeerBoat(id,peer,createMesh(T));
      peer.sailPanels=true;
      mpLog('peer',String(id).slice(0,6),'is drawn with its own mast and sails');
    }catch(error){
      console.warn('Remote sail panels',error);
    }finally{peer.cuttingSails=false;}
  }
  async function loadPeerBoat(id,peer){
    peer.loadingHull=true;
    try{
      await loadVehicleShell(peer.vehicle.asset);
      if(peers.get(id)!==peer)return;
      showPeerBoat(id,peer,peer.vehicle.presentation.createBoatMesh(T));
      peer.mesh.group.visible=false;
    }catch(error){
      peer.retryHullAt=performance.now()+10000;
      console.warn('Remote sailboat mesh',error);
    }finally{
      peer.loadingHull=false;
    }
  }
  function remove(id,departed=true){
    lifts.leave(id);
    starters.delete(id);engineStates.delete(id);
    if(departed){
      penalties.delete(id);raceLegs.delete(id);raceLegHeard.delete(id);raceLegAsked.delete(id);
      remotePresentations.delete(id);
    }
    clearWake(id);
    const peer=peers.get(id);
    if(peer){discardPeerBoat(peer);peer.sub?.removeFromParent();peer.drone?.removeFromParent();peer.motorboat?.removeFromParent();
      peer.cruiser?.dispose();
      peer.modelView?.dispose();
      if(peer.vehicle.capabilities.peerHullClass){boatCount--;trafficChanged=true;}
      peers.delete(id);}
  }
  function leave(){duckRadio.bind(null);repositoryModels.connect(null);lifts.bind(null);resetChannel=null;lastReset=pendingReset=undefined;finishes.clear();finishChannel=null;if(seaClock)retainedOffset=seaClock.offset;const old=room;npc.connect(null);laps?.connect(null);chatChannel=null;lapChannel=null;starterChannel=null;engineChannel=null;starters.clear();engineStates.clear();encounterChannel=null;encounter=undefined;lastEncounterSend=-Infinity;penaltyChannel=null;lastPenaltySend=-Infinity;ourPenalty=0;penalties.clear();lampStates.clear();lamps.length=0;sentLamp=undefined;room=null;action=null;lastPoseTime=lastPoseKind=undefined;seaClock=null;clockChannel=clockPauseChannel=null;lastClockSend=-Infinity;lastWakeStamp=-Infinity;wakeChannel=null;wakeOptOut.clear();weatherChannel=null;weatherRows=null;gustChannel=null;gustReports.clear();lastGustSend=-Infinity;if(old){
      const closing=old.leave().catch(error=>console.warn('Room cleanup failed',error));
      roomClosing=closing;
      void closing.then(()=>{if(roomClosing===closing)roomClosing=null;});
    }
    for(const id of remotePresentations.keys())removePresentation(id);
    nextLocalPresentationAt=-Infinity;
    playerModel=playerSampleAt=undefined;playerGeneration=playerSequence=0;
    acceptedPlayers.clear();statePeers.clear();stateFormatIssue='';
    for(const id of peers.keys())remove(id);participants.clear();peerNames.clear();playerPositions.clear();nameChannel=positionChannel=null;lastPositionSend=-Infinity;sailViewPeers.clear();raceLegPeers.clear();raceLegs.clear();raceLegHeard.clear();raceLegAsked.clear();failedPeers.clear();
    nextPoseAt=-Infinity;lastPoseSent=localAnchor=localPosePosition=undefined;
    poseCount=missedPoseSlots=poseLateness.length=0;report();}
  function setControlPolicy(kind,label){
    if(typeof kind!=='string'||typeof label!=='string')return;
    if(ourPolicy?.[0]===kind&&ourPolicy[1]===label)return;
    ourPolicy=[kind,label.slice(0,80)];
    lastPolicySend=-Infinity;
  }
  function join(transport,name=roomName,options={},channel=name){
    if(room)return;
    const {signal,isCurrent,locked}=options;
    const network=options.network??fleetNetwork();
    const relays=network.signaling==='torrent'?network.torrentTrackers:network.discoveryRelays;
    const settings=options.endpoint?{...network,turnProviders:[...network.turnProviders,options.endpoint]}:network;
    const turn=fleetTurnLoader(settings,options.servers,signal);
    const config={appId:fleetAppId,relayConfig:{urls:relays},
      rtcConfig:{iceServers:network.stunServers.map(urls=>({urls}))}};
    const start=()=>{
      if(!room&&!signal?.aborted&&isCurrent?.()!==false)startRoom(transport,name,network,channel,config,turn,locked);
    };
    const afterPreviousRoom=()=>roomClosing?roomClosing.then(start):start();
    // Tracker SDP is forwarded by a fixed announce protocol. Include any
    // explicitly configured relay candidates in its original ICE exchange.
    if(network.signaling==='torrent'&&turn.load){
      return turn.load().then(servers=>{config.turnConfig=servers;return afterPreviousRoom();});
    }
    if(turn.load)config.loadTurnServers=turn.load;
    return afterPreviousRoom();
  }
  function startRoom(transport,name,network,channel,config,turn,locked){
    finishes.clear();
    sharedCourse=undefined;nextCourseSend=-Infinity;
    if(name!==roomName)retainedOffset=0;
    roomName=name;
    selfId=transport.selfId;
    connectionIssue='';unanswered=false;turnLoads=Boolean(turn.load);
    waitingForPrivateHost=Boolean(locked);
    let active;
    active=room=joinFleetRoom(transport,config,channel,{
      onJoinError({error,peerId}){
        if(!active||room!==active||participants.has(peerId)||!String(error).includes('after exchanging SDP'))return;
        const firstFailure=!failedPeers.has(peerId);
        failedPeers.set(peerId,performance.now()+60000);
        connectionIssue=turn.load?'Peer found · Connection failed. Retrying…':
          'Peer found · Direct connection failed. Add a TURN provider in Network settings.';
        report();
        if(firstFailure)active.recover(12000);
      }
    });
    room.onRecover=()=>{
      if(!failedPeers.size)connectionIssue='Rediscovering peers';
      report();
    };
    room.turnStatus=turn.status;
    const courseFrames=room.makeAction('race-course-v1',{latest:true});
    const classicFrameSize=classicBuoyFrameSize+12;
    room.publishCourse=frame=>{
      let data=frame;
      if(!npc.habitat.raceCourse){
        data=new Float32Array(classicFrameSize);
        data.set(frame.subarray(0,classicBuoyFrameSize));
        data.set(frame.subarray(raceBuoyFrameSize),classicBuoyFrameSize);
      }
      return courseFrames.send(new Uint8Array(data.buffer)).catch(()=>{});
    };
    courseFrames.onMessage=(packet,{peerId})=>{
      if(room!==active||npc.host||peerId!==npc.owner||!participants.has(peerId)||
        !(packet instanceof Uint8Array)||![classicFrameSize,raceCourseFrameSize].includes(packet.byteLength/4))return;
      const frame=new Float32Array(packet.slice().buffer);
      if(!frame.every(value=>Number.isFinite(value)&&Math.abs(value)<5000))return;
      if(frame.length===raceCourseFrameSize)sharedCourse=frame;
      else{
        sharedCourse=new Float32Array(raceCourseFrameSize);
        sharedCourse.set(frame.subarray(0,classicBuoyFrameSize));
        sharedCourse.set(frame.subarray(classicBuoyFrameSize),raceBuoyFrameSize);
      }
    };
    const knownRelays=room.makeAction('discovery-list');
    knownRelays.onMessage=(addresses,{peerId})=>{
      if(room===active&&participants.has(peerId))suggestFleetRelays(addresses);
    };
    // A host that established a room with other players shares its history ID.
    // Connected clients keep it through host migration and distinguish a second
    // independently established room when the two partitions meet.
    const histories=room.makeAction('room-history');
    let historyId,lastHistory=-Infinity,membershipChanged=performance.now();
    histories.onMessage=(id,{peerId})=>{
      if(room!==active||!participants.has(peerId)||typeof id!=='string'||!/^[a-f0-9]{8}(?:-[a-f0-9]{4}){3}-[a-f0-9]{12}$/i.test(id))return;
      if(!historyId&&peerId===npc.owner)historyId=id;
      else if(historyId&&id!==historyId&&!active.historyConflict){
        active.historyConflict=true;
        report();
      }
    };
    room.updateHistory=now=>{
      if(!participants.size||now-lastHistory<3000)return;
      if(!historyId&&npc.host&&now-membershipChanged>2500)historyId=crypto.randomUUID();
      if(!historyId)return;
      lastHistory=now;
      histories.send(historyId).catch(()=>{});
    };
    npc.connect(room.makeAction('harbor-npcs'),selfId,id=>{
      if(room!==active)return;
      if(id===selfId){
        kickPending=true;
        leave();
        reportKick();
      }else{
        active.exclude(id);
        remove(id);
      }
    });
    repositoryModels.connect(room);
    resetChannel=room.makeAction('fleet-reset');
    resetChannel.onMessage=(message,{peerId})=>{
      if(room!==active||npc.owner!==peerId||!participants.has(peerId)||
        !Array.isArray(message)||message.length!==2)return;
      const [sequence,slot]=message;
      if(!Number.isSafeInteger(sequence)||sequence<1||!Number.isInteger(slot)||slot<0||slot>99||
        (lastReset?.peerId===peerId&&sequence<=lastReset.sequence))return;
      lastReset={peerId,sequence};
      if(resetHandler)resetHandler(slot);
      else pendingReset=slot;
    };
    encounterChannel=room.makeAction('shark-scene',{latest:true});
    encounterChannel.onMessage=(rows,{peerId})=>{
      if(room!==active||npc.host||peerId!==npc.owner||!participants.has(peerId))return;
      const sizes=[10,8,6,30,18,48,3,10];
      if(!Array.isArray(rows)||(rows.length!==7&&rows.length!==8)||!rows.every((row,i)=>
        Array.isArray(row)&&row.length===sizes[i]&&row.every(Number.isFinite)))return;
      const previous=encounter?.owner===peerId&&encounter.rows[7]?{at:encounter.at,rows:encounter.rows}:null;
      encounter={owner:peerId,at:performance.now(),rows,previous};
    };
    lifts.bind(room,participants,id=>{
      const capabilities=peers.get(id)?.vehicle.capabilities;
      return capabilities?.sternLift?'motorboat':capabilities?.liftRider?'sub':undefined;
    },selfId);
    engineChannel=room.makeAction('engine-run');
    engineChannel.onMessage=(running,{peerId})=>{
      if(room===active&&participants.has(peerId)&&typeof running==='boolean')engineStates.set(peerId,running);
    };
    starterChannel=room.makeAction('engine-start');
    starterChannel.onMessage=(remaining,{peerId})=>{
      if(room!==active||!participants.has(peerId)||!Number.isFinite(remaining)||remaining<0||remaining>1)return;
      if(remaining===0){starters.delete(peerId);return;}
      // A delayed countdown packet belongs to the same crank until the driver
      // reports zero. Once it has ended locally, it cannot restart the sample.
      const end=performance.now()+1000*remaining;
      starters.set(peerId,Math.min(end,starters.get(peerId)??Infinity));
    };
    penaltyChannel=room.makeAction('race-flag');
    penaltyChannel.onMessage=(turns,{peerId})=>{
      if(room!==active||!participants.has(peerId)||!Number.isInteger(turns)||turns<0||turns>100)return;
      if(turns)penalties.set(peerId,turns);
      else penalties.delete(peerId);
    };
    controlPolicies.clear();
    duckRadio.bind(room.makeAction('duck-choir-v2',{latest:true}),selfId,id=>npc.peerPingMs(id,performance.now()),id=>participants.has(id));
    policyChannel=room.makeAction('seat-policy');
    policyChannel.onMessage=(policy,{peerId})=>{
      if(room!==active||!participants.has(peerId)||!Array.isArray(policy)||policy.length!==2)return;
      const [kind,label]=policy;
      if(typeof kind==='string'&&/^[a-z]{1,12}$/.test(kind)&&typeof label==='string'&&label.length<=80&&label.trim())
        controlPolicies.set(peerId,[kind,label.trim()]);
    };
    positionChannel=room.makeAction('player-anchor',{latest:true});
    positionChannel.onMessage=(packet,{peerId})=>{
      if(room!==active||!participants.has(peerId)||!(packet instanceof Uint8Array)||packet.byteLength!==16)return;
      const [stamp,x,y,z]=new Float32Array(packet.slice().buffer);
      if(![stamp,x,y,z].every(Number.isFinite)||stamp<=0||Math.max(Math.abs(x),Math.abs(y),Math.abs(z))>1e6)return;
      let anchor=playerPositions.get(peerId);
      if(anchor&&stamp<=anchor.stamp)return;
      if(!anchor){
        anchor={position:new T.Vector3(),deadline:new ReceiveDeadline(anchorPeriod)};
        playerPositions.set(peerId,anchor);
      }
      anchor.stamp=stamp;anchor.arrival=performance.now();anchor.position.set(x,y,z);
      anchor.deadline.receive(anchor.arrival);
    };
    nameChannel=room.makeAction('player-name');
    nameChannel.onMessage=(value,{peerId})=>{
      if(room!==active||!participants.has(peerId))return;
      const name=playerDisplayName(value);
      if(name===undefined||name===(peerNames.get(peerId)??''))return;
      if(name)peerNames.set(peerId,name);else peerNames.delete(peerId);
      report();
    };
    chatChannel=room.makeAction('room-chat');
    chatChannel.onMessage=(message,{peerId})=>{
      if(room===active&&participants.has(peerId)&&typeof message==='string'&&message.length<=400&&message.trim())
        chat?.receive(roster.get(peerId)??'Player',message.trim());
    };
    lapChannel=room.makeAction('best-laps');
    connectLeaderboard();
    finishChannel=room.makeAction('race-finish');
    finishChannel.onMessage=(packet,{peerId})=>{
      if(room!==active||!participants.has(peerId)||!Array.isArray(packet))return;
      const [type,heat,at,name]=packet;
      if(type==='crossed'&&npc.host&&packet.length===3)
        finishes.propose(heat,at,peerId,roster.get(peerId)??'Player',performance.now());
      else if(peerId===npc.owner&&packet.length===4&&(type==='winner'||type==='history')){
        if(finishes.accept(heat,at,name)&&type==='winner')onFinish?.();
      }
    };
    seaClock=new FleetSeaClock(selfId);
    publishedClockPause=undefined;
    seaClock.offset=retainedOffset;
    clockChannel=room.makeAction('sea-clock');
    clockChannel.onMessage=(sample,{peerId})=>{
      if(room===active)seaClock.observe(peerId,sample,performance.now());
    };
    // Leave the two-field clock message readable by existing clients.
    clockPauseChannel=room.makeAction('sea-clock-pause');
    clockPauseChannel.onMessage=(paused,{peerId})=>{
      if(room===active)seaClock.observePause(peerId,paused,performance.now());
    };
    if(weather){
      weatherRows={};
      for(const [key,value] of Object.entries(weather.read())){
        weatherRows[key]=[-seaClock.joined,selfId,value];
      }
      weatherChannel=room.makeAction('weather');
      weatherChannel.onMessage=(sample,{peerId})=>{
        if(room!==active||peerId!==npc.owner||npc.host||!sample||typeof sample!=='object')return;
        // Older hosts advertised storm as a time-of-day preset.
        if(Array.isArray(sample.timeOfDay))sample={...sample,sky:sample.timeOfDay};
        else if(!sample.storm&&Array.isArray(sample.sky)&&sample.sky.length===3){
          const [rev,host,sky]=sample.sky;
          sample={...sample,sky:[rev,host,sky==='Storm'?'Day':sky],storm:[rev,host,sky==='Storm']};
        }
        const changes={};
        for(const [key,valid] of Object.entries(weatherValid)){
          const row=sample[key],prior=weatherRows[key];
          if(!Array.isArray(row)||row.length!==3)continue;
          const [revision,id,value]=row;
          if(!Number.isSafeInteger(revision)||typeof id!=='string'||id.length>128||!valid(value))continue;
          if(prior[1]===peerId&&revision<prior[0])continue;
          weatherRows[key]=row;
          if(value!==prior[2])changes[key]=value;
        }
        if(Object.keys(changes).length)weather?.apply(changes);
      };
    }
    gustChannel=room.makeAction('wind-travel');
    gustChannel.onMessage=(report,{peerId})=>{
      if(room===active && Array.isArray(report) && report.length===3 && report.every(Number.isFinite))
        gustReports.set(peerId,report);
    };
    wakePreference=room.makeAction('wake-pref');
    wakePreference.onMessage=(value,{peerId})=>{
      if(room!==active||!participants.has(peerId))return;
      if(value===0)wakeOptOut.add(peerId);
      else if(value===1)wakeOptOut.delete(peerId);
    };
    wakeChannel=room.makeAction('hull-wake',{latest:true});
    wakeChannel.onMessage=(packet,{peerId})=>{if(room===active&&acceptsWakes)receiveWake(packet,peerId);};
    imagingChannel=room.makeAction('imaging-hit');
    imagingChannel.onMessage=(sample,{peerId})=>{
      const peer=peers.get(peerId),now=performance.now();
      if(room!==active||peer?.kind!=='motorboat'||!Array.isArray(sample)||!(sample.length===2||sample.length===5))return;
      const [sequence,range]=sample;
      if(!Number.isSafeInteger(sequence)||sequence<=(peer.lastHitSequence??0)||!Number.isFinite(range)||range<0||range>36)return;
      if(sample.length===5){
        if(!sample.slice(2).every(x=>Number.isFinite(x)&&Math.abs(x)<1e7))return;
        imagingSource.fromArray(sample,2);
      }else if(peer.motorboat?.visible)imagingSource.copy(peer.motorboat.position);
      else return;
      peer.lastHitSequence=sequence;
      if(now-(peer.lastHitAt??-Infinity)<650)return;
      peer.lastHitAt=now;onImagingHit?.(imagingSource);
    };
    lampChannel=room.makeAction('sub-lamp');
    lampChannel.onMessage=(on,{peerId})=>{
      if(room===active && participants.has(peerId) && typeof on==='boolean')lampStates.set(peerId,on);
    };
    raceLegProtocol=room.makeAction('leg-format');
    raceLegProtocol.onMessage=(format,{peerId})=>{
      if(room===active&&participants.has(peerId)&&format===raceLegFormat)raceLegPeers.add(peerId);
    };
    raceLegChannel=room.makeAction('race-leg');
    raceLegChannel.onMessage=(message,{peerId})=>{
      if(room!==active||!participants.has(peerId))return;
      raceLegHeard.add(peerId);
      const leg=readRaceLeg(message);
      if(leg)raceLegs.set(peerId,leg);
      else raceLegs.delete(peerId);
      // A report in this format (or the empty list of a player not racing) shows that the peer reads reports too,
      // so it is sent ours even if its announcement never arrived.
      if(leg||Array.isArray(message)&&!message.length)raceLegPeers.add(peerId);
    };
    action=room.makeAction(stateAction,{latest:true});
    const stateSchema=room.makeAction('state-schema');
    const stateSchemaAck=room.makeAction('schema-ack');
    function acceptStateSchema(version,peerId){
      const entry=statePeers.get(peerId);
      if(room!==active||!entry||typeof version!=='string'||!version||version.length>256)return false;
      entry.version=version;
      return true;
    }
    // One side can lose its application link while the other retains the
    // same version. Reply to every announcement, without echoing replies.
    stateSchema.onMessage=(version,{peerId})=>{
      if(acceptStateSchema(version,peerId))stateSchemaAck.send(fleetProtocol,{target:peerId}).catch(()=>{});
    };
    stateSchemaAck.onMessage=(version,{peerId})=>{acceptStateSchema(version,peerId);};
    room.checkStateSchemas=now=>{
      const incompatible=[];
      for(const [id,entry] of statePeers){
        if(entry.version===undefined&&now-entry.sentAt>=3000){
          entry.sentAt=now;
          stateSchema.send(fleetProtocol,{target:id}).catch(()=>{});
        }
        if(entry.version!==fleetProtocol&&(entry.version!==undefined||now-entry.joinedAt>=9000))
          incompatible.push(playerName(id));
      }
      const issue=incompatible.length?
        incompatible.join(', ')+(incompatible.length===1?' is':' are')+' on a different version. Reload to update.':'';
      if(issue!==stateFormatIssue){stateFormatIssue=issue;report();}
    };
    room.onPeerJoin=id=>{
      if(room!==active)return;
      failedPeers.delete(id);
      if(!failedPeers.size)connectionIssue='';
      nextPoseAt=-Infinity;
      nextEngineStatusAt=-Infinity;
      lastPolicySend=-Infinity;
      participants.add(id);npc.join(id);lifts.publish(id);repositoryModels.sync(id);
      membershipChanged=performance.now();
      statePeers.set(id,{joinedAt:membershipChanged,sentAt:membershipChanged});
      stateSchema.send(fleetProtocol,{target:id}).catch(()=>{});
      if(network.discoveryRelays.length)knownRelays.send(network.discoveryRelays,{target:id}).catch(()=>{});
      if(npc.host&&clockPaused)clockPauseChannel.send(true,{target:id}).catch(()=>{});
      const peer=peers.get(id);
      if(peer){peer.leftAt=undefined;peer.lastRotorDraw=undefined;peer.awaitingPose=true;peer.driveAt=peer.driveRPM=undefined;}
      sailViewPeers.set(id,-Infinity);
      raceLegHeard.delete(id);raceLegAsked.set(id,1);
      raceLegProtocol.send(raceLegFormat,{target:id}).catch(()=>{});
      if(localName)nameChannel.send(localName,{target:id}).catch(()=>{});
      laps?.send(id);
      if(npc.host)for(const {heat,at,name} of finishes.history())
        finishChannel.send(['history',heat,at,name],{target:id}).catch(()=>{});
      sentLamp=undefined;
      wakePreference.send(Number(acceptsWakes),{target:id}).catch(()=>{});
      lastWeatherSend=-Infinity;
      report();
    };
    room.onPeerLeave=id=>{
      if(room!==active)return;
      duckRadio.forget(id);lifts.leave(id);participants.delete(id);acceptedPlayers.delete(id);statePeers.delete(id);sailViewPeers.delete(id);raceLegPeers.delete(id);raceLegs.delete(id);raceLegHeard.delete(id);raceLegAsked.delete(id);npc.leave(id);lampStates.delete(id);
      membershipChanged=performance.now();
      wakeOptOut.delete(id);seaClock.remove(id);gustReports.delete(id);
      controlPolicies.delete(id);peerNames.delete(id);playerPositions.delete(id);
      if(!remotePresentations.get(id)?.keepOnDeparture)removePresentation(id);
      clearWake(id);
      const peer=peers.get(id);
      if(peer){peer.leftAt=performance.now();trafficChanged=true;}
      report();
    };
    action.onMessage=(packet,{peerId})=>{
      if(room!==active||statePeers.get(peerId)?.version!==fleetProtocol)return;
      const previous=acceptedPlayers.get(peerId);
      const records=readStateFrame(packet,peerId,(_id,{entity,model,generation})=>{
        const schema=vehicleCatalog[model]?.presentation?.schema;
        if(entity!=='player'||!schema)return;
        return {schema,generation,previous};
      });
      if(!records)return;
      const [record]=records;
      const now=performance.now();
      const vehicle=vehicleCatalog[record.model];
      let replica=remotePresentations.get(peerId);
      if(replica&&(replica.model!==record.model||previous&&record.generation!==previous.generation)){
        removePresentation(peerId);
        replica=undefined;
      }
      if(!replica){
        replica=vehicle.presentation.createReplica({T,scene,id:peerId,model:record.model,periodMs:posePeriod,
          onEffect:(...args)=>onPresentationEffect?.(...args),acceptVehicle,renderVehicle,disposeVehicle:id=>remove(id,false)});
        replica.model=record.model;
        remotePresentations.set(peerId,replica);
      }
      acceptedPlayers.set(peerId,record);
      replica.accept(record,now);
      mpPoseLog('receive',peerId,record,now);
    };report();
  }
  function acceptVehicle(peerId,record,now){
    const {kind,data,rotorSpeeds,driveRPM,sailView,rigContacts}=record.fields;
    data[215]=record.sampledAt/1000;
    let peer=peers.get(peerId);
    if(!peer){
      if(peers.size>=visiblePeerLimit){
        const departed=[...peers].find(([,candidate])=>candidate.leftAt!==undefined);
        if(departed)remove(departed[0]);
      }
      if(peers.size>=visiblePeerLimit)return;
      const vehicle=vehicleCatalog[record.model];
      peer={id:peerId,vehicle,state:kind==='boat'?new Float32Array(207):null,kind,timeline:new PeerTimeline(215,posePeriod),cat:!!data[207],
        retryHullAt:0,target:new T.Vector3(),rotation:new T.Quaternion()};
      if(vehicle.capabilities.peerHullClass)boatCount++;
      peers.set(peerId,peer);
    }else if(peer.awaitingPose){
      peer.awaitingPose=false;
      peer.motion=undefined;
      peer.timeline=new PeerTimeline(215,posePeriod);
      peer.droneContactArmed=false;
      peer.rotorSpeedSample=peer.rigContacts=null;
      peer.sailView=peer.sailViewBefore=undefined;
    }
    if(kind==='boat'&&!peer.mesh&&!peer.loadingHull&&performance.now()>=peer.retryHullAt)loadPeerBoat(peerId,peer);
    if(peer.timeline.receiveAt(data,record.sampledAt,now)){
      if(motionStatsEnabled){
        peer.motion??=new PeerMotionStats(T);
        peer.motion.receive(peer.timeline.latest.sent,now);
      }
      if(peer.vehicle.capabilities.peerHullClass)trafficChanged=true;
      if(rotorSpeeds)rememberRotorSpeeds(peer,record.sampledAt/1000,rotorSpeeds,now);
      if(driveRPM){peer.driveAt=now;peer.driveRPM=driveRPM;}
      if(rigContacts){
        peer.rigContacts={...rigContacts,stamp:record.sampledAt};
        trafficChanged=true;
      }
      if(sailView){
        sailView.at=record.sampledAt;
        sailView.span=Math.max(sailViewPeriod,Math.min(sailViewFarPeriod,sailView.at-(peer.sailView?.at??-Infinity)));
        peer.sailViewBefore=peer.sailView;
        peer.sailView=sailView;
        cutPeerSails(peerId,peer);
      }
    }
  }
  function poseDue(now,kind,time){
    return room&&participants.size&&now>=nextPoseAt&&Number.isFinite(time)&&
      (time!==lastPoseTime||kind!==lastPoseKind);
  }
  function publishPose(now,snapshot){
    const {kind,cat,poseTime}=snapshot;
    // A stalled solver may remain visible locally and cannot renew a peer's contacts.
    if(!poseDue(now,kind,poseTime))return;
    const vehicle=vehicleForRole(kind,cat),adapter=vehicle?.presentation;
    const sample=adapter?.capture?.(now,snapshot);
    if(!sample)return;
    if(sample.engine){
      const [starter,engine]=sample.engine,starting=starter>0;
      if(now>=nextEngineStatusAt||starting!==lastStarterActive||engine!==lastEngineStatus){
        nextEngineStatusAt=now+2000;lastStarterActive=starting;lastEngineStatus=engine;
        starterChannel.send(starter).catch(()=>{});
        if(typeof engine==='boolean')engineChannel.send(engine).catch(()=>{});
      }
    }
    const late=Number.isFinite(nextPoseAt)?now-nextPoseAt:0,missed=Math.floor(late/posePeriod);
    nextPoseAt=Math.max(now+posePeriod/2,now+posePeriod-late%posePeriod);
    poseCount++;missedPoseSlots+=missed;
    poseLateness.push(late);
    if(poseLateness.length>32)poseLateness.shift();
    lastPoseSent=now;lastPoseTime=poseTime;lastPoseKind=kind;
    (localPosePosition??=new T.Vector3()).set(...sample.position);
    adapter.sendState(sample,snapshot,now,{
      participants,peerFor:id=>peers.get(id),history:sailViewPeers,npc,
      send:(payload,target)=>publishPlayerState(vehicle.id,payload,now,target),
      reportShapes(within){
        if(mpDebug&&sailViewTargets!==within+'/'+participants.size){
          sailViewTargets=within+'/'+participants.size;
          mpLog('sail shape sent to',within,'of',participants.size,'peers');
        }
      },
    });
  }
  function publishAnchor(now,position,zOffset=0){
    if(!room||!participants.size||now-lastPositionSend<anchorPeriod)return;
    lastPositionSend=now;
    const {x,y,z}=position;
    (localAnchor??=new T.Vector3()).set(x,y,z+zOffset);
    positionChannel.send(new Uint8Array(Float32Array.of(now/1000,x,y,z+zOffset).buffer)).catch(()=>{});
  }
  function frame(now,s,cat,extra,sub,drone,kind,lampOn,aircraft,motor,motorState,radarTime,mastRotation,subRPM,poseTime,engineBoat,engineBoatState,{localRig,sailView,cameraPosition,playerPosition,localPresentation,workerPose}={}){
    lamps.length=cruisers.length=engineBoats.length=drones.length=submarines.length=0;
    tickFinishes(now);
    if(!room)return;
    room.checkStateSchemas(now);
    if(playerPosition)publishAnchor(now,playerPosition);
    if(localPresentation&&participants.size&&now>=nextLocalPresentationAt){
      nextLocalPresentationAt=now+posePeriod;
      const captured=localPresentation.capture(now);
      if(captured&&(localPresentation.model!==playerModel||captured.sampledAt!==playerSampleAt))
        publishPlayerState(localPresentation.model,captured.payload,captured.sampledAt);
    }
    let failuresChanged=false;
    for(const [id,until] of failedPeers)if(now>=until){
      failedPeers.delete(id);failuresChanged=true;
    }
    if(failuresChanged){
      if(!failedPeers.size)connectionIssue='';
      report();
    }
    npc.tick(now);
    repositoryModels.frame(now,radarTime);
    room?.updateHistory(now);
    if(npc.host&&participants.size>visiblePeerLimit){
      // All links use the existing host moderation protocol so overflow peers
      // are removed by the same authority that manages the running fleet.
      const newcomer=[...participants].slice(visiblePeerLimit).find(id=>npc.canKick(id));
      if(newcomer)void npc.kick(newcomer);
    }
    syncLeaderboard();
    if(participants.size&&now-lastRaceLegSend>=1000){
      lastRaceLegSend=now;
      if(mpDebug&&raceLegTargets!==raceLegPeers.size+'/'+participants.size){
        raceLegTargets=raceLegPeers.size+'/'+participants.size;
        mpLog('race leg sent to',raceLegPeers.size,'of',participants.size,'peers');
      }
      // An empty list says that this player is not racing.
      for(const target of raceLegPeers)raceLegChannel.send(ourRaceLeg??[],{target}).catch(()=>{});
      for(const id of participants){
        const asked=raceLegAsked.get(id)??0;
        if(raceLegHeard.has(id)||asked>=raceLegAnnouncements)continue;
        raceLegAsked.set(id,asked+1);
        raceLegProtocol.send(raceLegFormat,{target:id}).catch(()=>{});
      }
    }
    if(participants.size&&now-lastPenaltySend>=1500){
      lastPenaltySend=now;
      penaltyChannel.send(ourPenalty).catch(()=>{});
    }
    if(ourPolicy&&participants.size&&now-lastPolicySend>=3000){
      lastPolicySend=now;
      policyChannel.send(ourPolicy).catch(()=>{});
    }
    if(shownHost!==npc.owner){
      shownHost=npc.owner;report();
      if(weatherRows&&npc.host){
        for(const row of Object.values(weatherRows))row[1]=selfId;
        lastWeatherSend=-Infinity;
      }
    }
    if(npc.host && weatherChannel && participants.size && now-lastWeatherSend>=(weatherChanged?125:3000)){
      lastWeatherSend=now;weatherChanged=false;
      // A combined sky preset lets earlier clients display rain. Their revision
      // must advance when either of the two independent settings changes.
      const {sky,storm}=weatherRows;
      const version=sky[0]<0&&storm[0]<0?Math.max(sky[0],storm[0]):Math.max(0,sky[0])+Math.max(0,storm[0]);
      const legacySky=[version,selfId,storm[2]?'Storm':sky[2]];
      weatherChannel.send({...weatherRows,timeOfDay:sky,sky:legacySky}).catch(()=>{});
    }
    if(kind==='sub' && participants.size && lampOn!==sentLamp){
      sentLamp=lampOn;
      lampChannel.send(lampOn).catch(()=>{if(room && sentLamp===lampOn)sentLamp=undefined;});
    }
    if(!workerPose&&poseDue(now,kind,poseTime))
      publishPose(now,{s,cat,extra,sub,drone,kind,aircraft,motor,motorState,mastRotation,subRPM,poseTime,engineBoat,engineBoatState,localRig,sailView});
    const view={s,sub,drone,kind,radarTime,cameraPosition};
    for(const [id,replica] of remotePresentations){
      if(replica.render?.(now,view)!==false)continue;
      mpPoseLog('expire',id,acceptedPlayers.get(id),now);
      removePresentation(id);
    }
  }
  function renderVehicle(id,now,{s,sub,drone,kind,radarTime,cameraPosition}){
    const peer=peers.get(id);
    if(!peer)return;
    if(peer.leftAt!==undefined&&now-peer.leftAt>=reconnectGrace){remove(id);return;}
    if(peer.mesh)peer.mesh.group.visible=true;
    const {left:p,right:d,fraction:f}=peer.timeline.presentationAt(now);
    if(peer.kind==='motorboat'){
      if(!peer.cruiser){peer.cruiser=cabinCruiser(T);peer.motorboat=peer.cruiser.group;addSpawnedModel(scene,peer.motorboat);}
      drawGhost(T,scene,peer,'motorboat',peer.motorboat,216,p,d,f);
      const blend=Math.max(0,Math.min(1,f));
      peer.cruiser.update(now/1000,p[208]+blend*(d[208]-p[208]),d[209],d.subarray(210,214),radarTime);
      const starter=starters.get(peer.id);
      peer.cruiser.engineRunning=engineStates.get(peer.id);
      peer.cruiser.starterRemaining=starter===undefined?0:Math.max(0,(starter-now)/1000);
      const hoist=lifts.remote.get(id);
      peer.cruiser.setLift(hoist?.level??1,hoist?.cable,hoist?.poseCarrier,Boolean(hoist?.rider),hoist?.pose,hoist?.goal);
      cruisers.push(peer.cruiser);
      peer.motion?.render(now,peer.motorboat,peer.timeline.presentationTime);
      return;
    }
    const {drawEnginePeer}=peer.vehicle.presentation;
    if(drawEnginePeer){
      const boat=drawEnginePeer({T,scene,peer,p,d,f,now,interpolateRigidPose});
      if(boat)engineBoats.push(boat);
      peer.motion?.render(now,peer.modelView?.group,peer.timeline.presentationTime);
      return;
    }
    if(d[216]===1 && !sub && !remoteSub && !loadingSub && now>=retrySubAt){
      loadingSub=Promise.resolve(loadVehicleShell(vehicleCatalog.sub.asset))
        .then(()=>{remoteSub=surveyVehicle(T,vehicleShell(vehicleCatalog.sub.asset));})
        .catch(error=>{retrySubAt=performance.now()+10000;console.warn('Remote submarine mesh',error);})
        .finally(()=>{loadingSub=null;});
    }
    drawGhost(T,scene,peer,'sub',sub??remoteSub,216,p,d,f);
    if(peer.sub?.visible){
      peer.sub.userData.thrusterRPM=peer.leftAt===undefined&&now-peer.driveAt<2000?peer.driveRPM:undefined;
      submarines.push(peer.sub);
      const on=lampStates.get(peer.id)??true;
      for(const {light,lens} of peer.surveyLamps){
        light.visible=on;
        if(lens)lens.visible=on;
        if(on)lamps.push(light);
      }
    }
    if(d[224]===1&&!drone&&!remoteAirframe&&!loadingAirframe&&now>=retryAirframeAt){
      loadingAirframe=import('./drone.mjs').then(({remoteDroneMesh})=>remoteDroneMesh(T))
        .then(mesh=>{remoteAirframe=mesh;})
        .catch(error=>{retryAirframeAt=performance.now()+10000;console.warn('Remote drone mesh',error);})
        .finally(()=>{loadingAirframe=null;});
    }
    drawGhost(T,scene,peer,'drone',drone??remoteAirframe,224,p,d,f);
    if(peer.drone?.visible){
      spinPeerRotors(peer,now,receivedRotorSpeeds(peer,now,2200));
      const rotorSpeeds=receivedRotorSpeeds(peer,now,650);
      if(rotorSpeeds&&peer.leftAt===undefined){
        drones.push({group:peer.drone,rotorSpeeds});
      }
    }
    if(peer.motion&&peer.kind!=='boat')
      peer.motion.render(now,peer[peer.kind],peer.timeline.presentationTime);
    if(!peer.mesh)return;
    // A remote hull's pose still interpolates every frame. Reduce sail
    // deformation work when its screen footprint is small.
    const measured=peer.timeline.latest.data;
    const range=kind==='boat'&&s&&peer.leftAt===undefined&&peer.timeline.age(now)<650?
      Math.hypot(measured[0]-s[0],measured[1]-s[1]):Infinity;
    // Ease toward the current solver pose as the two hulls approach.
    const contactBlend=1-T.MathUtils.smoothstep(range,5.8,9);
    const rig=contactBlend>.5?measured:d;
    const distant=cameraPosition&&Math.hypot(rig[0]-cameraPosition.x,rig[1]-cameraPosition.y)>160;
    if(peer.rigFrame!==rig&&(!distant||now-(peer.rigDrawAt??-Infinity)>=400)){
      peer.rigDrawAt=now;
      // With a shape from the sender the copy has the sender's own mast and cloth. Without one it is drawn from the pose alone.
      const view=peer.sailPanels?peer.sailView:undefined;
      const shape=view?(peer.sailShape=blendSailView(peer.sailViewBefore,view,
        1+(peer.timeline.presentationTime-view.at)/view.span,peer.sailShape)):
        peer.sailPanels?peer.sailShape:undefined;
      peer.mesh.update(rig,rig.subarray(208,210),peer.cat?rig.subarray(210,212):null,null,
        null,null,null,undefined,{mastRotation:rig[216]===0&&rig[218]===1&&Math.abs(rig[217])<2?rig[217]:undefined,
          rig:shape?.rig,cloth:shape?.cloth});
      peer.rigFrame=rig;
    }
    const state=peer.state;
    for(const i of [0,1,3,4,5]){
      const presented=p[i]+(d[i]-p[i])*f;
      state[i]=presented+(measured[i]-presented)*contactBlend;
    }
    const heading=p[2]+Math.atan2(Math.sin(d[2]-p[2]),Math.cos(d[2]-p[2]))*f;
    const correction=measured[2]-heading;
    state[2]=heading+Math.atan2(Math.sin(correction),Math.cos(correction))*contactBlend;
    peer.mesh.setPose(state);
    peer.motion?.render(now,peer.mesh.group,peer.timeline.presentationTime);
  }
  const traffic=new Float64Array(9*channels),contactTilts=new Float64Array(2*channels);
  const contactPeers=Array(channels).fill(null);
  const contactRigs=sailContactSlots(channels);
  const collisionRank=()=>sailCollisionRank(selfId??'local');
  function peerRig(peer,now){
    const rig=peer.rigContacts,pose=peer.timeline.latest;
    if(peer.cat&&rig&&pose&&peer.timeline.age(now)<650&&Math.abs(rig.stamp-pose.sent)<230)return rig.values;
  }
  function drawRigContacts(painter,now){
    for(const peer of peers.values())drawSailContact(painter,peer.mesh?.group,peerRig(peer,now));
  }
  function contacts(e,n){
    trafficChanged=false;traffic.fill(0);contactTilts.fill(0);contactPeers.fill(null);
    contactRigs.clear();
    const now=performance.now();
    const nearby=[];
    for(const peer of peers.values()){
      if(!peer.vehicle.capabilities.peerHullClass||peer.leftAt!==undefined||peer.awaitingPose||!peer.timeline.latest)continue;
      const data=peer.timeline.latest.data,offset=peer.kind==='motorboat'?217:0;
      nearby.push({peer,distance:(data[offset]-e)**2+(data[offset+1]-n)**2});
    }
    nearby.sort((a,b)=>a.distance-b.distance);
    let slot=0;
    for(const {peer} of nearby){
      if(slot===channels)break;
      if(!peer.timeline.writeTraffic(now,traffic,9*slot,peer.kind==='motorboat'))continue;
      const data=peer.timeline.latest.data;
      contactPeers[slot]={id:peer.id,sheet:data[6]};
      if(peer.kind==='motorboat'){
        hullEuler.setFromQuaternion(hullQuarter.fromArray(data,220),'ZYX');
        contactTilts.set([hullEuler.x,hullEuler.y],2*slot);
      }else{
        traffic[9*slot]=1+sailCollisionRank(peer.id);
        contactTilts.set([data[4],data[5]],2*slot);
        contactRigs.set(slot,peerRig(peer,now));
      }
      slot++;
    }
    return traffic;
  }
  const rotorWakeRows=new Float64Array(48);
  function rotorWakes(position,now,patrols=[]){
    const nearby=[];
    function add(row){
      const distance2=(row[1]-position[0])**2+(row[2]-position[1])**2+(row[3]-position[2])**2;
      if(distance2<144)nearby.push({row,distance2});
    }
    for(const row of patrols)add(row);
    for(const peer of peers.values()){
      if(peer.kind!=='drone'||peer.leftAt!==undefined||peer.awaitingPose||peer.timeline.age(now)>650)continue;
      const speeds=receivedRotorSpeeds(peer,now,650);
      if(!speeds||!speeds.some(speed=>speed>0))continue;
      const data=peer.timeline.latest.data;
      const quaternionNorm=Math.hypot(data[228],data[229],data[230],data[231]);
      if(quaternionNorm<.5||quaternionNorm>1.5)continue;
      add([1,data[225],data[226],data[227],data[231],data[228],data[229],data[230],...speeds]);
    }
    rotorWakeRows.fill(0);
    nearby.sort((a,b)=>a.distance2-b.distance2).slice(0,4).forEach(({row},i)=>rotorWakeRows.set(row,12*i));
    return rotorWakeRows;
  }
  const droneContactRows=new Float64Array(4*14);
  const contactPosition=new T.Vector3(),contactTarget=new T.Vector3();
  const contactRotation=new T.Quaternion(),contactTurn=new T.Quaternion();
  function droneContacts(position,now,patrols=[]){
    const nearby=[];
    function add(row){
      const distance2=(row[1]-position[0])**2+(row[2]-position[1])**2+(row[3]-position[2])**2;
      if(distance2<2.25)nearby.push({row,distance2});
    }
    for(const row of patrols)add(row);
    for(const peer of peers.values()){
      if(peer.kind!=='drone'||peer.leftAt!==undefined||peer.awaitingPose||peer.timeline.age(now)>650)continue;
      const {left,right,fraction}=peer.timeline.at(now);
      contactPosition.fromArray(left,225).lerp(contactTarget.fromArray(right,225),fraction);
      const distance2=(contactPosition.x-position[0])**2+(contactPosition.y-position[1])**2+
        (contactPosition.z-position[2])**2;
      // Clients can start at the same coordinates. Enable contact once they
      // have separated so the overlapping initial poses produce no impact.
      if(distance2>.60**2)peer.droneContactArmed=true;
      if(!peer.droneContactArmed||distance2>=2.25)continue;
      contactRotation.fromArray(left,228).normalize().slerp(contactTurn.fromArray(right,228).normalize(),fraction);
      const {x,y,z}=contactPosition,{w,x:qx,y:qy,z:qz}=contactRotation;
      const latest=peer.timeline.latest,prior=peer.timeline.samples.at(-2);
      const from=left===right?prior?.data:left,to=left===right?latest.data:right;
      const dt=from&&(to[215]>0&&from[215]>0?to[215]-from[215]:(latest.sent-(prior?.sent??latest.sent))*.001);
      let ve=0,vn=0,vu=0,we=0,wn=0,wu=0;
      if(dt>.005&&dt<.5){
        ve=(to[225]-from[225])/dt;vn=(to[226]-from[226])/dt;vu=(to[227]-from[227])/dt;
        if(Math.hypot(ve,vn,vu)>40)ve=vn=vu=0;
        contactTurn.fromArray(to,228).normalize().multiply(contactRotation.fromArray(from,228).normalize().invert());
        const {x,y,z,w}=contactTurn,norm=Math.hypot(x,y,z);
        if(norm>1e-7){
          const rate=Math.min(30,2*Math.atan2(norm,Math.abs(w))/dt)*Math.sign(w||1)/norm;
          we=x*rate;wn=y*rate;wu=z*rate;
        }
      }
      add([1,x,y,z,w,qx,qy,qz,ve,vn,vu,we,wn,wu]);
    }
    droneContactRows.fill(0);
    nearby.sort((a,b)=>a.distance2-b.distance2).slice(0,4).forEach(({row},i)=>droneContactRows.set(row,14*i));
    return droneContactRows;
  }
  const deck=new Float64Array(14);
  function nearbyDeck(east,north,now){
    let nearest,limit=10;
    for(const peer of peers.values()){
      const {landingDeck,peerPose}=peer.vehicle.capabilities;
      if(!landingDeck||peerPose!=='rigged'||peer.leftAt!==undefined||peer.awaitingPose||!peer.timeline.latest||peer.timeline.age(now)>650)continue;
      const {data}=peer.timeline.latest;
      const distance=Math.hypot(east-data[0],north-data[1]);
      if(distance<limit){nearest=data;limit=distance;}
    }
    deck.fill(0);
    if(nearest){
      const [e,n,yaw,z,roll,pitch]=nearest;
      deck.set([1,nearest[207],e,n,z,yaw,roll,-pitch,nearest[212],nearest[213],0,0,0,nearest[214]]);
    }
    return deck;
  }
  const vesselDecks=new Float64Array(4*14);
  const deckRotation=new T.Quaternion(),deckEuler=new T.Euler(0,0,0,'ZYX');
  function peerDeckPose(data,cruiser){
    if(!cruiser)return [data[0],data[1],data[3],data[2],data[4],-data[5]];
    deckEuler.setFromQuaternion(deckRotation.fromArray(data,220).normalize(),'ZYX');
    return [data[217],data[218],data[219],deckEuler.z,deckEuler.x,-deckEuler.y];
  }
  function nearbyDecks(east,north,now,patrols,parked,local){
    const nearby=[];
    function add(row){
      const distance2=(east-row[2])**2+(north-row[3])**2;
      if(distance2<36)nearby.push({row,distance2});
    }
    if(parked&&encounter?.rows[7]&&encounter.owner===npc.owner&&now-encounter.at<650){
      const {previous,at,rows}=encounter;
      const pose=values=>[values[0],values[1],values[2],values[5],values[3],-values[4]];
      const deck=pose(rows[7]);
      const before=previous?pose(previous.rows[7]):deck;
      const twist=deckTwist(...before,...deck,(at-(previous?.at??at))*.001,deck[3],deck[5],0,0,0,0);
      add([1,3,...deck,...Object.values(twist)]);
    }
    for(const row of patrols??[])add(row);
    for(const peer of peers.values()){
      const {landingDeck,peerPose,peerHullClass}=peer.vehicle.capabilities;
      if(!landingDeck||peer.leftAt!==undefined||peer.awaitingPose||!peer.timeline.latest||peer.timeline.age(now)>650)continue;
      const cruiser=peerPose==='rigid';
      const {left,right,fraction}=peer.timeline.at(now);
      const k=cruiser?217:0;
      if((east-left[k])**2+(north-left[k+1])**2>=64)continue;
      const leftPose=peerDeckPose(left,cruiser),rightPose=left===right?leftPose:peerDeckPose(right,cruiser);
      const pose=deckPose(...leftPose,...rightPose,fraction);
      const latest=peer.timeline.latest,prior=peer.timeline.samples.at(-2);
      const before=left===right?(left===latest.data&&prior?peerDeckPose(prior.data,cruiser):null):leftPose;
      const after=left===right?leftPose:rightPose;
      const dt=left===right?(latest.sent-(prior?.sent??latest.sent))*.001:
        left[215]>0&&right[215]>0?right[215]-left[215]:(latest.sent-(prior?.sent??latest.sent))*.001;
      const rates=cruiser?null:deckPlanarRates(left[212],left[213],left[214],right[212],right[213],right[214],fraction);
      const twist=deckTwist(...(before??after),...after,dt,pose.yaw,pose.pitch,
        Number(!cruiser),rates?.ve??0,rates?.vn??0,rates?.yawRate??0);
      add([1,peerHullClass,...Object.values(pose),...Object.values(twist)]);
    }
    vesselDecks.fill(0);
    // Reserve slot zero while this client owns a cruiser simulation, so
    // delayed FMU reactions can never be applied to the wrong vessel.
    if(local)vesselDecks.set([1,3,...local]);
    const reserved=local===null?0:1;
    nearby.sort((a,b)=>a.distance2-b.distance2).slice(0,4-reserved)
      .forEach(({row},i)=>vesselDecks.set(row,14*(i+reserved)));
    return vesselDecks;
  }
  function seaTime(local,now,paused){
    if(typeof paused==='boolean')clockPaused=paused;
    if(!room)return local+retainedOffset;
    const phase=seaClock.sample(local,now,npc.owner);
    if(!npc.host){
      publishedClockPause=undefined;lastClockSend=-Infinity;
      return phase;
    }
    if(participants.size&&publishedClockPause!==clockPaused){
      publishedClockPause=clockPaused;
      clockPauseChannel.send(clockPaused).catch(()=>{});
    }
    if(participants.size&&now-lastClockSend>=250){
      lastClockSend=now;
      clockChannel.send([seaClock.joined,phase]).catch(()=>{});
    }
    return phase;
  }
  function windAnchor(phase,now,east,north,localEast,localNorth){
    const report=room&&seaClock.leader!==selfId?gustReports.get(seaClock.leader):undefined;
    if(report && report!==appliedReport){
      anchor.set([phase-report[0],report[1],report[2],localEast,localNorth]);
      appliedReport=report;
    }else if(!report && appliedReport){
      // Preserve the committed position on handover. The FMU keeps integrating wind travel.
      anchor.set([0,east,north,localEast,localNorth]);
      appliedReport=undefined;
    }
    if(room && seaClock.leader===selfId && participants.size && now-lastGustSend>=250){
      gustChannel.send([phase,east,north]).catch(()=>{});
      lastGustSend=now;
    }
    return anchor;
  }
  const hullEuler=new T.Euler(0,0,0,'ZYX'),hullQuarter=new T.Quaternion();
  function players(){
    return [...participants].map(id=>{
      const model=remotePresentations.get(id)?.model??peers.get(id)?.vehicle.id;
      return {id,name:roster.get(id)??'Player',model,penalty:penalties.get(id)??0,raceLeg:raceLegs.get(id),controlPolicy:controlPolicies.get(id)};
    });
  }
  const carrierPosition=new T.Vector3(),carrierTarget=new T.Vector3();
  const carrierRotation=new T.Quaternion(),carrierTurn=new T.Quaternion();
  function rigidPose(id,kind,now,latest=false){
    const peer=peers.get(id);
    if(peer?.kind!==kind||peer.leftAt!==undefined||peer.awaitingPose||
      !peer.timeline.latest||peer.timeline.age(now)>2500)return;
    // Rendering uses the buffered pose. A new free launch needs the most recent
    // carrier measurement after loading finishes.
    const {left,right,fraction}=latest?{left:peer.timeline.latest.data,right:peer.timeline.latest.data,fraction:0}:
      peer.timeline.at(now);
    if(right[216]!==1)return;
    interpolateRigidPose(carrierPosition,carrierRotation,carrierTarget,carrierTurn,216,left,right,fraction);
    hullEuler.setFromQuaternion(carrierRotation,'ZYX');
    const {x,y,z}=carrierPosition,yaw=hullEuler.z,heel=hullEuler.x,pitch=hullEuler.y;
    const {x:qx,y:qy,z:qz,w:qw}=carrierRotation;
    let ve=0,vn=0,vu=0,we=0,wn=0,wu=0;
    const span=peer.timeline.motionSpan(left,right);
    if(span&&span.from[216]===1&&span.to[216]===1){
      const {from,to,dt}=span;
      ve=(to[217]-from[217])/dt;vn=(to[218]-from[218])/dt;vu=(to[219]-from[219])/dt;
      // SLERP has constant world angular velocity through each snapshot interval.
      carrierTurn.fromArray(to,220).normalize().multiply(carrierRotation.fromArray(from,220).normalize().invert());
      const norm=Math.hypot(carrierTurn.x,carrierTurn.y,carrierTurn.z);
      if(norm>1e-8){
        const rate=Math.sign(carrierTurn.w||1)*2*Math.atan2(norm,Math.abs(carrierTurn.w))/(norm*dt);
        we=carrierTurn.x*rate;wn=carrierTurn.y*rate;wu=carrierTurn.z*rate;
      }
    }
    const cy=Math.cos(yaw),sy=Math.sin(yaw);
    const rollRate=(cy*we+sy*wn)/Math.max(.0001,Math.cos(pitch));
    const pitchRate=cy*wn-sy*we,yawRate=wu+Math.sin(pitch)*rollRate;
    return {id,kind,hull:kind==='motorboat'?3:0,player:true,x,y,z,qw,qx,qy,qz,yaw,heel,pitch,ve,vn,vu,we,wn,wu,rollRate,pitchRate,yawRate};
  }
  function liftCarrier(id,now,latest=false){return rigidPose(id,'motorboat',now,latest);}
  function collisionBodies(kind,position,now,rows,exclude,liftStates){
    rows.fill(0);liftStates?.fill(0);
    if(!position)return;
    let offset=0;
    for(const [id,peer] of peers){
      if(peer.kind!==kind||id===exclude||offset+14>rows.length)continue;
      if(kind==='sub'){
        if(lifts.local.rider===id)continue;
        let carried=false;
        for(const state of lifts.remote.values())if(state.rider===id){carried=true;break;}
        if(carried)continue;
      }else if(selfId&&lifts.remote.get(id)?.rider===selfId)continue;
      const body=rigidPose(id,kind,now,true);
      if(!body||Math.hypot(position.x-body.x,position.y-body.y,position.z-body.z)>12)continue;
      const {x,y,z,qw,qx,qy,qz,ve,vn,vu,we,wn,wu}=body;
      // A spawn/disconnect discontinuity cannot supply a physical relative velocity.
      if(![x,y,z,qw,qx,qy,qz,ve,vn,vu,we,wn,wu].every(Number.isFinite)||Math.hypot(ve,vn,vu)>18)continue;
      if(liftStates){
        const lift=lifts.remote.get(id),index=2*(offset/14);
        liftStates[index]=lift?.level??0;liftStates[index+1]=lift?.rate??0;
      }
      // Contact runs on the physics clock. Advance at most one transmit
      // interval from the last measurement while waiting for its successor.
      const dt=Math.min(.1,Math.max(0,.001*peer.timeline.age(now)));
      carrierRotation.set(qx,qy,qz,qw);
      const spin=Math.hypot(we,wn,wu);
      if(spin>1e-8){
        carrierTarget.set(we/spin,wn/spin,wu/spin);
        carrierRotation.premultiply(carrierTurn.setFromAxisAngle(carrierTarget,spin*dt));
      }
      rows.set([1,x+dt*ve,y+dt*vn,z+dt*vu,carrierRotation.w,carrierRotation.x,
        carrierRotation.y,carrierRotation.z,ve,vn,vu,we,wn,wu],offset);offset+=14;
    }
  }
  function vessels(now){
    const result=[];
    for(const [id,peer] of peers){
      if(peer.leftAt!==undefined||peer.awaitingPose||!peer.timeline.latest||peer.timeline.age(now)>2500)continue;
      const {peerHullClass:hull,peerPose}=peer.vehicle.capabilities;
      const rigid=peerPose==='rigid',aircraft=peer.vehicle.category==='aircraft';
      const d=peer.timeline.latest.data,k=rigid?(aircraft?225:217):0;
      let ve=k?0:d[212],vn=k?0:d[213],yaw=d[2],heel=d[4],pitch=d[5],yawRate=k?0:d[214];
      if(rigid&&!aircraft){
        hullEuler.setFromQuaternion(hullQuarter.fromArray(d,k+3),'ZYX');
        yaw=hullEuler.z;heel=hullEuler.x;pitch=hullEuler.y;
        const old=peer.timeline.samples.at(-2),dt=old?(peer.timeline.latest.sent-old.sent)*.001:0;
        if(dt>.005&&dt<1){
          ve=(d[k]-old.data[k])/dt;vn=(d[k+1]-old.data[k+1])/dt;
          hullEuler.setFromQuaternion(hullQuarter.fromArray(old.data,k+3),'ZYX');
          const angle=yaw-hullEuler.z;
          yawRate=Math.atan2(Math.sin(angle),Math.cos(angle))/dt;
        }
      }
      result.push({id,kind:peer.kind,player:true,x:d[k],y:d[k+1],z:d[k+(k?2:3)],hull,yaw,heel,pitch,yawRate,ve,vn,rig:peerRig(peer,now),rank:sailCollisionRank(id)});
    }
    return result;
  }
  function detachView(){
    setResetHandler(undefined);
    status=weather=crew=laps=onImagingHit=chat=onFinish=onKicked=onPresentationEffect=undefined;
  }
  function attachView(bindings){
    ({scene,status,weather,crew,laps,onImagingHit,chat,onFinish,onKicked,onPresentationEffect}=bindings);
    repositoryModels.attachScene(scene);
    for(const peer of peers.values()){
      for(const part of [peer.mesh?.group,peer.sub,peer.drone,peer.motorboat,peer.modelView?.group]){
        if(part)scene.add(part);
      }
    }
    connectLeaderboard();
    if(weatherRows)weather?.apply(Object.fromEntries(Object.entries(weatherRows).map(([key,row])=>[key,row[2]])));
    report();
    reportKick();
  }
  function resumeClock(phase){
    retainedOffset=phase;
    seaClock?.resume(phase);
    lastPoseTime=lastPoseKind=undefined;
    lastWakeStamp=-Infinity;
  }
  function seatRemoteRiders(localCruiser){
    function seat(carrier,lift){
      const peer=peers.get(lift.rider);
      if(!carrier?.visible||!peer?.sub?.visible)return;
      seatRider(T,peer.sub,carrier,lift.level,measuredPoseInCarrier(T,carrier,lift));
    }
    if(lifts.local.rider)seat(localCruiser,lifts.local);
    for(const [id,lift] of lifts.remote)if(lift.rider)seat(peers.get(id)?.motorboat,lift);
  }
  function nameplateSubject(id,kind,now){
    if(!participants.has(id))return;
    const peer=peers.get(id);
    if(vehicleCatalog[kind]?.presentation?.usesPlayerAnchor){
      const anchor=playerPositions.get(id);
      if(anchor&&now-anchor.arrival<2000&&anchor.stamp*1000>=(peer?.timeline.latest?.sent??0))return anchor.position;
    }
    if(peer?.vehicle.id!==kind||peer.awaitingPose||peer.timeline.age(now)>2500)return;
    if(peer.kind==='boat')return peer.mesh?.group;
    return peer.modelView?.group??peer[peer.kind];
  }
  function playerAnchor(id,latest){
    const anchor=playerPositions.get(id),kind=controlPolicies.get(id)?.[0];
    if(kind)return vehicleCatalog[kind]?.runtime==='habitat'?anchor:undefined;
    return anchor&&(!latest||anchor.stamp*1000>=latest.sent-650)?anchor:undefined;
  }
  function peerDistance(id,now){
    const local=now-lastPositionSend<=650?localAnchor:localPosePosition;
    if(!local)return;
    const peer=peers.get(id),latest=peer?.timeline.latest,anchor=playerAnchor(id,latest);
    if(anchor)return local.distanceTo(anchor.position);
    if(!latest)return;
    const {data}=latest;
    if(peer.kind==='boat')return Math.hypot(local.x-data[0],local.y-data[1],local.z-data[3]);
    const offset=peer.kind==='drone'?225:217;
    return Math.hypot(local.x-data[offset],local.y-data[offset+1],local.z-data[offset+2]);
  }
  function overdueNearbyPoseSlots(id,now){
    if(!(peerDistance(id,now)<=80))return 0;
    const peer=peers.get(id),latest=peer?.timeline.latest;
    const anchor=playerAnchor(id,latest);
    if(anchor)return anchor.deadline.overdue(now);
    return latest&&!peer.awaitingPose?peer.timeline.receiveDeadline.overdue(now):0;
  }
  function networkPerformance(now){
    let pingMs,poseAgeMs,nearbyPeers=0,missedSlots=0,overdueSlots=0;
    const recentStart=now-2000;
    for(const id of participants){
      const ping=npc.peerPingMs(id,now);
      if(Number.isFinite(ping))pingMs=Math.max(pingMs??0,ping);
      if(!(peerDistance(id,now)<=80))continue;
      const peer=peers.get(id),timeline=peer?.awaitingPose?undefined:peer?.timeline;
      const anchor=playerAnchor(id,timeline?.latest);
      const deadline=anchor?.deadline??timeline?.receiveDeadline;
      if(!Number.isFinite(deadline?.lastArrival))continue;
      nearbyPeers++;
      poseAgeMs=Math.max(poseAgeMs??0,now-deadline.lastArrival);
      const overdue=deadline.overdue(now);
      overdueSlots+=overdue;
      missedSlots+=overdue-deadline.overdue(recentStart);
      for(const gap of deadline.receiveGaps)if(gap.endMs>=recentStart){
        missedSlots+=gap.missedSlots-deadline.missedSlots(recentStart-gap.startMs);
      }
    }
    return {peerCount:participants.size,nearbyPeers,pingMs,poseAgeMs,missedSlots,overdueSlots};
  }
  async function diagnostics(){
    const active=room;
    if(!active)return null;
    const summary=await active.diagnostics();
    if(room!==active)return null;
    const now=performance.now(),late=poseLateness.slice().sort((a,b)=>a-b);
    const pendingSlots=Number.isFinite(nextPoseAt)?Math.max(0,Math.floor((now-nextPoseAt)/posePeriod)):0;
    const poses={periodMs:posePeriod,sent:poseCount,missed:missedPoseSlots+pendingSlots,pendingSlots,p95LateMs:late[Math.ceil(.95*late.length)-1],
      lastSendMs:lastPoseSent===undefined?undefined:now-lastPoseSent};
    return {...summary,poses,paths:summary.paths.map(path=>{
      const peer=peers.get(path.id),distanceM=peerDistance(path.id,now);
      const nearby=distanceM!==undefined&&distanceM<=80;
      const timeline=peer?.awaitingPose?undefined:peer?.timeline;
      const latest=timeline?.latest,anchor=playerAnchor(path.id,latest);
      const pose=anchor?anchor.deadline.diagnostics(now):latest?timeline.diagnostics(now):undefined;
      const motion=(remotePresentations.get(path.id)?.motion??peer?.motion)?.summary(now);
      return {...path,name:playerName(path.id),distanceM,nearby,pose,motion};
    }),
      turn:active.turnStatus(),failure:stateFormatIssue||(failedPeers.size?connectionIssue:undefined)};
  }
  function syncCourse(now,race){
    if(!room)return;
    if(!npc.host){
      nextCourseSend=-Infinity;
      return sharedCourse;
    }
    sharedCourse=undefined;
    if(!participants.size||now<nextCourseSend)return;
    const frame=raceCourseFrame(race);
    if(frame){
      nextCourseSend=now+100;
      room.publishCourse(frame);
    }
  }
  return {duckRadio,repositoryModels,diagnostics,networkPerformance,overdueNearbyPoseSlots,measureBandwidth:enabled=>room?.measureBandwidth(enabled),lifts,liftCarrier,collisionBodies,seatRemoteRiders,nameplateSubject,join,leave,recover:()=>room?.recover(),setResetHandler,resetFleet,poseDue,publishPose,publishAnchor,frame,sendChat,sendEncounter,receiveEncounter,recordFinish,fleetNumber,playerName,setPlayerName,npcName,raceWinner:finishes.get,syncCourse,hostCruiser:()=>peers.get(npc.owner)?.cruiser,detachView,attachView,resumeClock,get connected(){return Boolean(room);},get peerCount(){return participants.size;},setPenalty(turns){
    if(ourPenalty!==turns){ourPenalty=turns;lastPenaltySend=-Infinity;}
  },setRaceLeg(leg){ourRaceLeg=leg;},
  // The room is listed but no peer has connected (fleet-peer-expectation.mjs): tell the player as for a failed join.
  setUnanswered(value){
    if(!room||value===unanswered)return;
    unanswered=value;
    // Clearing it puts back what was shown before (e.g. 'Rediscovering peers') while no peer is connected.
    if(value){beforeUnanswered=connectionIssue;if(!participants.size)connectionIssue=unansweredText[turnLoads?0:1];}
    // Only while the unanswered message is still showing: a newer status (e.g. a recovery's) stays.
    else if(!failedPeers.size&&unansweredText.includes(connectionIssue))connectionIssue=participants.size?'':beforeUnanswered;
    report();
  },setControlPolicy,lamps,cruisers,engineBoats,drones,submarines,imagingHit,contacts,rotorWakes,droneContacts,nearbyDeck,nearbyDecks,npc,vessels,players,contactPeers,contactTilts,contactRigs,collisionRank,drawRigContacts,get hasPeers(){return participants.size>0;},needsTraffic(periodic){return trafficChanged || (periodic && boatCount>0);},seaTime,changeWeather,windAnchor,wakeSources,setWakeReception,get wantsWakeSource(){return !!room && participants.size>wakeOptOut.size;},get visible(){return [...peers.values()].filter(peer=>peer.mesh?.group.visible||peer.drone?.visible||peer.motorboat?.visible||peer.modelView?.group.visible||peer.sub?.visible).length;}};
}
