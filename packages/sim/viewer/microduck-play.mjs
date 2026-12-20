import {registerModelContacts,nearbyModelCapsules} from './model-contacts.mjs';
import {towelOrigin} from './boardwalk-towel.mjs';
import {addSpawnedModel} from './model-spawn.mjs';
import {createProfiledWorker} from './worker-profile.mjs';
import {loadMicroduckModel} from './microduck-model.mjs';
import {setMicroduckPose} from './microduck-skates.mjs';
import {localMicroduckPresentation} from './microduck-presentation.mjs';
import {openPolicyActor} from './live-policy-actor.mjs';
import {getAppliedPolicy} from './live-training-tasks.mjs';
import {walkCommand,walkFeatures,microduckPace,microduckFast} from './microduck-training.mjs';
import {offlineCatchUpSeconds} from './simulation-progress.mjs';
import {microduckDt,microduckWalkingBatch,microduckRecoveryWaterClearance} from './microduck-physics.mjs';
import {boardwalkSurfaceFromLayout,microduckSurface,microduckTipped,microduckHasFallSupport,taxiDeckHeight} from './microduck-ground.mjs';

const actionKeys={KeyC:'sit',KeyT:'sit',KeyK:'kick',KeyQ:'kickLeft',KeyE:'kickRight',KeyZ:'rollers'};
const fastKeys=['ShiftLeft','ShiftRight'];
const keys=new Set(['KeyW','KeyA','KeyS','KeyD','Space','ArrowUp','ArrowDown','ArrowLeft','ArrowRight',...fastKeys,...Object.keys(actionKeys)]);
const behaviorLabels={falling:'MicroDuck fell',settle:'Waiting to stand',stand:'Getting up',down:'Resting before another stand-up attempt',
  wet:'MicroDuck is in the water · Menu → Respawn',balance:'Preparing to sit',
  sit:'Sitting · C stand',rise:'Standing up',skateSeat:'Crouched on skates',kick:'Kicking',crouch:'Crouch-glide'};
const behaviorMotions={falling:'hold',settle:'hold',stand:'stand',down:'hold',wet:'hold',
  balance:'sit',sit:'sit',rise:'sit',crouch:'crouch',skateSeat:'crouch'};
const fallDebounceSeconds=.20,settleSeconds=.30,standSeconds=6,uprightSeconds=1,recoveryRestSeconds=2;

export function boardwalkSurface(group,roof,site){
  let layout;
  group.traverse(object=>{if(object.userData.centerline)layout=object.userData;});
  const {centerline,deckHeight,halfWidth,helipadSpurBounds,deckNormals}=layout;
  const terrain={layout:{centerline,deckHeight,halfWidth,helipadSpurBounds,deckNormals,towel:site&&towelOrigin(site)},roof};
  return {...boardwalkSurfaceFromLayout(terrain.layout,roof),terrain};
}

export async function playMicroduck(T,scene,site,walk,ground,footstep,canAdvance,signal,controller,rollers=false,positionServo=false){
  const robot=await loadMicroduckModel(T);
  if(rollers){
    try{await robot.prepareRollers(signal);}
    catch(error){robot.dispose();throw error;}
  }
  if(signal.aborted){robot.dispose();throw signal.reason;}
  site={...site};
  let ride,taxiId=0,deckFrame,ropeOffer,touchGrab=false,alertUntil=0;
  let water=()=>0,waterSnapshot,splash,current=()=>[0,0,0],onDeck,submerged=false,pickAt,requestAt=-Infinity,release=false,overload=0,ropeReady=false;
  const base=new T.Vector3(),env=new Float64Array(11);
  const beakPoint=new T.Vector3();
  let top=walk.heightAt(site.x,site.y)??walk.deckHeight;
  const subject=new T.Group(),pressed=new Set();
  addSpawnedModel(scene,robot.group);scene.add(subject);
  let viewSignal,mayStep,reportStep,onActuatorChange,requestedServo;
  const stepping=()=>!viewSignal?.aborted&&canAdvance();
  const worker=createProfiledWorker(new URL('./microduck-worker.mjs',import.meta.url),"MicroDuck");
  let state,drawnState,start,preparing=false,failure,modeError,next=0,speed=0,requestedAction;
  let behavior='walk',behaviorStart=0,tippedAt,uprightSince,kick='kickLeft';
  const songHead=new Float64Array(4),drawnHead=new Float64Array(4);
  const sample={head:drawnHead};
  const presentation=localMicroduckPresentation(T,robot,sample);
  let musicMouth=0,singingMouth=0,singingPart,choraleTarget,choraleSlot,choraleRank,seatedNear;
  let unregisterContacts;
  const wheelRotation=new T.Matrix4(),wheelFrames=[];
  function contactGeometry(){
    const {groundShapes,headGroundWire,selfShapes,wheelPose,wheelDimensions,fittedGround}=state??{};
    const frame=robot.group,geometry=[];
    if(fittedGround)geometry.push(...(robot.groundHullGeometry()??[]));
    else for(let i=0;i+3<groundShapes?.length;i+=4){
      const radius=groundShapes[i+3];
      if(radius>0)geometry.push({kind:'Sphere',frame,center:groundShapes.subarray(i,i+3),radius});
    }
    if(headGroundWire)geometry.push({kind:'Wire',frame,coords:headGroundWire});
    if(selfShapes)geometry.push({kind:'Capsule',frame,row:selfShapes,color:'#ffc067'});
    if(wheelPose&&wheelDimensions)for(let i=0;i<wheelDimensions.length/2;i++){
      if(!wheelFrames[i]){wheelFrames[i]=new T.Object3D();frame.add(wheelFrames[i]);}
      setMicroduckPose(wheelFrames[i],wheelRotation,wheelPose,i);
      geometry.push({kind:'Cylinder',frame:wheelFrames[i],radius:wheelDimensions[2*i],half:wheelDimensions[2*i+1]});
    }
    return geometry;
  }
  function joinContacts(){
    unregisterContacts?.();
    unregisterContacts=registerModelContacts(scene,subject,{frame:robot.group,center:subject.position,radius:.34,capsules:()=>state?.selfShapes,
      spheres:()=>state?.groundShapes,time:()=>state?.time,geometry:contactGeometry});
  }
  joinContacts();
  let mouth=0,mouthTime,touchForward=0,touchTurn=0;
  const planted=[false,false],lastStrike=[-Infinity,-Infinity];
  let policyActor,loadingPolicy;
  let lastReplyAt,drawnHeight;
  const requests=[];
  function setController(next){
    pressed.clear();touchForward=touchTurn=0;
    requestedAction=undefined;
    leaveChoraleSeat();
    seatedNear=choraleTarget=undefined;
    controller=next;
    if(controller&&['balance','sit','crouch'].includes(behavior))enter(behavior==='crouch'?'walk':'rise');
    if(!controller&&!loadingPolicy)loadingPolicy=openPolicyActor().then(value=>{policyActor=value;})
      .catch(error=>console.warn('MicroDuck policy corrections:',error));
  }
  setController(controller);
  const ready=new Promise((resolve,reject)=>{
    worker.onmessage=({data})=>{
      if(failure)return;
      if(data.taxiHandoff){
        if(data.error)modeError=data.error;
        if(ride?.taxiId===data.taxiId){ride.transferPending=false;ride.migrated=data.taxiHandoff==='attached';}
        return;
      }
      const replyAt=performance.now();
      const request=data.batchMore?requests[0]:requests.shift();
      const wallMs=replyAt-(data.batchIndex>0?lastReplyAt:request?.sentAt??replyAt);
      lastReplyAt=replyAt;
      if(data.error){
        if(data.recoverable){
          modeError=data.error;
          if(request?.servoSwitch)onActuatorChange?.(Boolean(state.positionServo));
          return;
        }
        failure=data.error;reject(Error(failure));return;
      }
      if(data.skipped){
        next-=1000*request.steps*microduckDt/clockRate;
        if(timer!==undefined)tick();
        return;
      }
      const dt=data.time-(state?.time??0);
      if(data.batchMore===false&&request?.endsAt>data.time){
        next-=1000*(request.endsAt-data.time)/clockRate;
      }
      speed=dt>0 ? .84*speed+.16*Math.hypot(data.rig[0]-state.rig[0],data.rig[1]-state.rig[1])/dt : 0;
      state=data;
      if(request?.servoSwitch)onActuatorChange?.(Boolean(data.positionServo));
      if(!start){
        start=data.rig.slice(0,2);
        robot.group.position.set(site.x-start[0],site.y-start[1],top);
      }
      const [x,y,z]=data.rig;
      if(dt>0){
        const x=site.x+data.rig[0]-start[0],y=site.y+data.rig[1]-start[1],level=water(x,y),height=top+data.rig[2];
        if(!submerged&&height<level+.025&&drawnHeight!==undefined&&drawnHeight>height){
          const down=(drawnHeight-height)/dt;
          if(down>.25)splash?.(x,y,level,down);
          submerged=true;
        }else if(height>level+.09)submerged=false;
        drawnHeight=height;
        overload=ride&&data.grip?.[3]>1.03?overload+dt:0;
        if(overload>.14)release=true;
      }
      if(dt<=0){
        enter('walk');tippedAt=uprightSince=undefined;kick='kickLeft';
        planted.fill(false);lastStrike.fill(-Infinity);
      }else if(!ride&&pickAt===undefined)updateBehavior(surface(x,y,z),z,data.rig[11],data.waterSurface);
      if(dt>0&&!data.rollers&&stepping()){
        for(let i=0;i<2;i++){
          const load=data.soleForces[i];
          if(load<.18)planted[i]=false;
          if(load<.72||planted[i])continue;
          planted[i]=true;
          if(data.time-lastStrike[i]<.12)continue;
          lastStrike[i]=data.time;
          const contact=surface(...data.probes.subarray(i*3,i*3+3));
          if(contact.worldHeight>=0)footstep(contact,load);
        }
      }
      subject.position.set(site.x+x-start[0],site.y+y-start[1],top+z+.05);
      reportStep?.({time:data.time,dt,wallMs,serviceMs:data.serviceMs,rollers:!!data.rollers,motion:data.motion});
      if(data.groundShapes||data.selfShapes)subject.userData.microduckCollision={
        time:data.time,origin:robot.group.position,groundShapes:data.groundShapes,
        fittedGround:data.fittedGround,
        headGroundWire:data.headGroundWire,selfShapes:data.selfShapes,status:data.selfContactStatus,
        wheelPose:data.wheelPose,wheelDimensions:data.wheelDimensions
      };
      resolve();
      if(timer!==undefined)tick();
    };
    worker.onerror=event=>{failure=event.message||'MicroDuck physics worker failed';reject(Error(failure));};
  });
  function send(request,endsAt){
    if(request.twist){
      base.set(site.x-start[0],site.y-start[1],top);
      request.transport={base:base.toArray(),deck:deckFrame};
      env.fill(0);
      if(ride&&!release){env[0]=1;for(let i=0;i<3;i++){env[1+i]=ride.tip[i]-request.transport.base[i];env[4+i]=ride.tipVelocity[i];}}
      env[7]=water(subject.position.x,subject.position.y)-top;
      env.set(current(),8);
      request.environment=env;
    }
    if(request.twist)request.modelCapsules=nearbyModelCapsules(scene,subject,subject.position,.36);
    requests.push({sentAt:performance.now(),endsAt,steps:request.steps,servoSwitch:request.positionServo!==undefined});
    worker.postMessage(request);
  }
  send({rollers,positionServo,warmAlternate:!controller,terrain:{...walk.terrain,shelfSamples:globalThis.harborBed?.shelf.samples,obstacles:walk.obstacles,site:{x:site.x,y:site.y},top}});
  const clear=()=>{pressed.clear();touchForward=touchTurn=0;};
  window.addEventListener('keydown',event=>{
    if(controller||viewSignal?.aborted||!keys.has(event.code)||event.ctrlKey||event.metaKey||event.altKey||document.querySelector('dialog[open]:not(.ground-station-side)')||
       event.target.closest?.('input,textarea,select,[contenteditable]'))return;
    if(event.code==='Space'&&event.target.closest?.('button,summary,a,[role=button]'))return;
    event.preventDefault();event.stopImmediatePropagation();
    if(event.code==='Space'&&(ride||ropeOffer)){if(!event.repeat)useBeak();return;}
    if(Object.hasOwn(actionKeys,event.code)){if(!event.repeat)requestedAction=actionKeys[event.code];}
    else pressed.add(event.code);
  },{signal,capture:true});
  window.addEventListener('keyup',event=>pressed.delete(event.code),{signal,capture:true});
  window.addEventListener('blur',clear,{signal});
  document.addEventListener('visibilitychange',clear,{signal});
  document.addEventListener('focusin',event=>{
    if(event.target.closest?.('input,textarea,select,dialog,[contenteditable]'))clear();
  },{signal});
  let timer,deadlineTimer,clockRate=1;
  signal.addEventListener('abort',()=>{
    clearInterval(timer);
    clearTimeout(deadlineTimer);
    unregisterContacts?.();worker.terminate();robot.group.removeFromParent();scene.remove(subject);
    robot.dispose();
  },{once:true});
  await ready;
  function beak(){
    const r=state.rig,j=9*12;
    beakPoint.set(r[j]+site.x-start[0],r[j+1]+site.y-start[1],r[j+2]+top);
    for(let i=0;i<3;i++)beakPoint.setComponent(i,beakPoint.getComponent(i)+.0135*r[j+3+i*3]+.0224086*r[j+4+i*3]-.0983*r[j+5+i*3]);
    return beakPoint;
  }
  function useBeak(){if(ride){release=true;return;}if(ropeOffer&&!state.rollers)touchGrab=true;}
  function pickPhase(){return pickAt===undefined?0:(state.time-pickAt)/4;}
  return {subject,presentation,
    useBeak,callTaxi(){requestAt=state.time;},get aboard(){return !!ride;},
    riderReport(){
      const point=beak(),floor=surface(...state.rig.subarray(0,3)).worldHeight;
      const supported=state.soleForces.some(f=>f>.4);
      return {clock:state.time,beak:point.toArray(),beakHeight:ride?.height??Math.max(.08,Math.min(.45,point.z-floor)),
        pickupYaw:Math.atan2(state.rig[6],state.rig[3]),
        pickupReady:supported&&pickAt===undefined&&behavior==='walk'&&speed<.06,
        grab:!!state.grip&&pickPhase()>=.50&&pickPhase()<=.54,call:state.time-requestAt<120,release,
        beakVelocity:state.grip?Array.from(state.grip.subarray(4,7)):[0,0,0],capacity:state.grip?.[7]??12.7,
        force:state.grip?Array.from(state.grip.subarray(0,3)):[0,0,0],supported};
    },
    taxi(frame,deck,parent,getPort){
      ropeOffer=frame?.phase===3;deckFrame=deck;
      ropeReady=ropeOffer&&(frame.handleReady??frame.rope>1.48);
      if((frame?.phase===4||frame?.phase===5)&&state.grip&&frame.tip?.length===3&&frame.tipVelocity?.length===3&&Number.isFinite(frame.time)){
        if(!ride){
          ride={height:Math.max(.09,Math.min(.32,beak().z-surface(...state.rig.subarray(0,3)).worldHeight)),
            start:frame.coupled?.rider??state.time,flightStart:frame.coupled?.flight??frame.time};
          requestAt=-Infinity;touchGrab=false;
          const port=getPort?.();
          if(port){ride.taxiId=++taxiId;ride.transferPending=true;worker.postMessage({parentPort:port,taxiId:ride.taxiId},[port]);}
          robot.group.userData.taxiPassenger=true;if(parent)parent.attach(robot.group);
        }
        Object.assign(ride,{tip:frame.tip,tipVelocity:frame.tipVelocity,time:frame.time});
      }else if(ride){
        const underfoot=taxiDeckHeight(deck,subject.position.x,subject.position.y);
        if(underfoot!==undefined&&Math.abs(subject.position.z-underfoot)<.35&&state.soleForces.some(x=>x>.4))onDeck=deck;
        if(ride.migrated||ride.transferPending)worker.postMessage({detachParent:true,taxiId:ride.taxiId});
        robot.group.userData.taxiPassenger=false;scene.attach(robot.group);robot.group.quaternion.identity();
        robot.group.position.set(site.x-start[0],site.y-start[1],top);
        ride=undefined;release=false;overload=0;pickAt=undefined;touchGrab=false;enter('walk');
      }
      if(onDeck&&!ride){
        const dx=subject.position.x-onDeck[0],dy=subject.position.y-onDeck[1],yaw=deck[3]-onDeck[3];
        const x=dx*Math.cos(yaw)-dy*Math.sin(yaw),y=dx*Math.sin(yaw)+dy*Math.cos(yaw);
        const ex=deck[0]-onDeck[0]+x-dx,ny=deck[1]-onDeck[1]+y-dy;
        if(taxiDeckHeight(deck,subject.position.x+ex,subject.position.y+ny)===undefined)onDeck=undefined;
        else{
          site.x+=ex;site.y+=ny;top+=deck[2]+deck[4]*x+deck[5]*y-onDeck[2]-onDeck[4]*dx-onDeck[5]*dy;
          robot.group.position.set(site.x-start[0],site.y-start[1],top);onDeck=deck;
        }
      }
      if(!ropeOffer&&!ride){touchGrab=false;pickAt=undefined;}
    },
    get hasTaxiFrame(){return !!deckFrame;},
    hearEvent(){alertUntil=performance.now()+1400;},
    get ropeOffered(){return ropeOffer;},
    setMusicMouth(open){musicMouth=open;},tofMount:robot.tofMount,acceptTof(frame){worker.postMessage({tof:frame});},setController,setProfileName:worker.setProfileName,setSingingMouth(value,part,head){
      singingMouth=value;singingPart=part;
      if(head)songHead.set(head);else songHead.fill(0);
    },
    get choraleActivity(){return singingPart?'Singing '+singingPart:choraleTarget?'Approaching singer':undefined;},
    setChoraleTarget(target,slot,rank){
      choraleTarget=controller?target:undefined;
      choraleSlot=slot;choraleRank=rank;
      if(seatedNear&&(!choraleTarget||Math.hypot(target.x-seatedNear.x,target.y-seatedNear.y)>.48)){
        leaveChoraleSeat();
      }
    },
    get seatedForChorale(){return !!seatedNear&&(behavior==='sit'||behavior==='skateSeat')&&state.time-behaviorStart>.65;},
    get positionServo(){return Boolean(state.positionServo);},
    setPositionServo(enabled){requestedServo=enabled;},
    setTouchDrive(forward,turn){touchForward=forward;touchTurn=turn;},get rollers(){return Boolean(state.rollers);},get failed(){return Boolean(failure);},clock:()=>state?.time,setClockRate(rate){
    if(rate===clockRate)return;
    clockRate=rate;next=0;
    clearTimeout(deadlineTimer);deadlineTimer=undefined;
    if(timer!==undefined)tick();
  },attachView(view){
    ({scene,ground,footstep,canAdvance,signal:viewSignal}=view);
    ({mayStep,reportStep,onActuatorChange,water,waterSnapshot,splash,current}=view);
    addSpawnedModel(scene,robot.group);scene.add(subject);joinContacts();
    clear();
  },startClock(){
    if(timer===undefined)timer=setInterval(tick,8);
  },draw(now){
    if(ride&&robot.group.parent!==scene){
      // Physics coordinates stay inertial while the drone owns the attached subtree and clock.
      const parent=robot.group.parent;
      parent.updateWorldMatrix(true,false);
      robot.group.position.copy(parent.worldToLocal(base.set(site.x-start[0],site.y-start[1],top)));
      parent.getWorldQuaternion(robot.group.quaternion).invert();
    }
    const bodyChanged=state!==drawnState;
    const revealScene=drawnState&&drawnState.rollers!==state.rollers?scene:undefined;
    const dt=Math.min(.10,(now-(mouthTime??now))/1000),target=ride?Number(release):pickAt!==undefined?Math.max(0,Math.min(1,(pickPhase()-.10)/.1,(.50-pickPhase())/.10)):singingPart?singingMouth:Math.max(musicMouth,Number(touchGrab||pressed.has('Space')));
    mouthTime=now;
    mouth+=(target-mouth)*-Math.expm1(-dt/(singingPart?.09:target?.026:.038));
    const attentive=now<alertUntil&&!singingPart&&!ride&&!ropeOffer;
    const headChanged=Boolean(singingPart||attentive||drawnHead.some(v=>v!==0));
    if(headChanged){
      const alpha=-Math.expm1(-dt/.09);
      for(let i=0;i<4;i++){
        const targetAngle=attentive&&i===1?.12:songHead[i];
        drawnHead[i]+=(targetAngle-drawnHead[i])*alpha;
        if(!singingPart&&Math.abs(drawnHead[i])<.0001)drawnHead[i]=0;
      }
    }
    sample.rig=state.rig;sample.wheels=state.rollers?state.wheelPose:undefined;sample.mouth=mouth;
    presentation.draw(now,{bodyChanged,headChanged,revealScene});
    drawnState=state;
  },status(){
    const keys=state.rollers?'W/S skate · A/D turn · C crouch · Space mouth · Z walk':
      'W/S walk · A/D turn · Shift 2× · C sit · Q/E kick · Space mouth · Z skates';
    if(failure||modeError)return failure??modeError;
    if(ride)return 'RDD2 rope taxi · Space to open beak and release';
    if(ropeOffer)return state.rollers?'RDD2 waiting · Z to remove skates for ground pick':pickAt!==undefined?'Grabbing the taxi handle':ropeReady?'Handle ready · Space or Grab rope':'RDD2 approaching with rope';
    if(state.time-requestAt<120)return 'RDD2 taxi requested';
    const activity=behaviorLabels[behavior]??keys;
    if(singingPart)return 'Singing '+singingPart+' · '+activity;
    return behaviorLabels[behavior]??speed.toFixed(2)+' m/s · '+keys;
  }};
  function leaveChoraleSeat(){
    if(!seatedNear)return;
    seatedNear=undefined;
    if(behavior==='balance'||behavior==='sit')enter('rise');
    if(behavior==='skateSeat')enter('walk');
  }
  function enter(nextBehavior){
    behavior=nextBehavior;
    behaviorStart=state.time;
  }
  // Pollen's fall debounce, settle and upright confirmation use simulation time.
  function updateBehavior(support,z,up,level=water(subject.position.x,subject.position.y)){
    const time=state.time,elapsed=time-behaviorStart,aboveGround=z-support.height;
    const tipped=microduckTipped(up,aboveGround,['walk','kick','kickPause'].includes(behavior));
    if(top+z<=level){if(behavior!=='wet')enter('wet');return;}
    if(behavior==='wet')enter('falling');
    if(behavior==='down'){if(elapsed>=recoveryRestSeconds)enter('settle');return;}
    if(behavior==='falling'){
      if(microduckHasFallSupport(aboveGround,state.soleForces))enter('settle');
    }else if(behavior==='settle'){
      if(elapsed>=settleSeconds){uprightSince=undefined;enter('stand');}
    }else if(behavior==='stand'){
      const weightOnFeet=state.soleForces[0]+state.soleForces[1]>1;
      if(up>.85&&aboveGround>.065&&weightOnFeet)uprightSince??=time;
      else uprightSince=undefined;
      if(uprightSince!==undefined&&time-uprightSince>=uprightSeconds){tippedAt=undefined;enter('walk');}
      else if(elapsed>=standSeconds)enter('down');
    }else{
      if(tipped)tippedAt??=time;
      else tippedAt=undefined;
      if(tippedAt!==undefined&&time-tippedAt>=fallDebounceSeconds)enter('falling');
      else if(behavior==='balance'&&elapsed>=.8)enter('sit');
      else if(behavior==='rise'&&elapsed>=2)enter('walk');
      else if(behavior==='kick'&&elapsed>=.5){kick=kick==='kickLeft'?'kickRight':'kickLeft';enter('kickPause');}
      else if(behavior==='kickPause'&&elapsed>=.4)enter('walk');
      else if(behavior==='crouch'&&elapsed>=3.5)enter('walk');
    }
  }
  function surface(localX,localY,localZ){
    const sample=microduckSurface(walk,ground,site,start,top,localX,localY,localZ);
    const z=taxiDeckHeight(deckFrame,sample.x,sample.y);
    if(z!==undefined&&z>sample.worldHeight-.05)return {...sample,height:z-top,worldHeight:z,wood:true};
    return sample;
  }
  function walkTwist(){
    if(ride||ropeOffer&&controller)return [0,0,0];
    if(controller){
      const heading=Math.atan2(state.rig[6],state.rig[3]);
      return controller({position:subject.position,heading,time:state.time,choraleTarget,choraleSlot,choraleRank,
        sitNearby(){
          if(behavior!=='walk'||!choraleTarget)return;
          seatedNear={x:choraleTarget.x,y:choraleTarget.y};
          enter(state.rollers?'skateSeat':'balance');
        }});
    }
    const up=pressed.has('KeyW')||pressed.has('ArrowUp'),back=pressed.has('KeyS')||pressed.has('ArrowDown');
    const left=pressed.has('KeyA')||pressed.has('ArrowLeft'),right=pressed.has('KeyD')||pressed.has('ArrowRight');
    const forward=Math.max(-1,Math.min(1,Number(up)-Number(back)+touchForward));
    const turn=Math.max(-1,Math.min(1,Number(left)-Number(right)+touchTurn));
    if(state.rollers)return [(forward>=0?.6:.5)*forward,0,.3*turn];
    let twist=[microduckPace(forward),0,1.4*turn];
    const checkpoint=getAppliedPolicy('microduck');
    if(checkpoint&&policyActor&&twist.some(Boolean))
      twist=walkCommand(twist,policyActor.decide(checkpoint.weights,walkFeatures(twist),undefined,0,true));
    if(fastKeys.some(key=>pressed.has(key)))return microduckFast(twist);
    return twist;
  }
  function recoveryBatchLimit(from){
    let transition;
    if(behavior==='stand')transition=Math.min(behaviorStart+standSeconds,(uprightSince??state.time)+uprightSeconds);
    else if(behavior==='settle')transition=behaviorStart+settleSeconds;
    else if(behavior==='down')transition=behaviorStart+recoveryRestSeconds;
    else if(behavior==='walk'&&tippedAt!==undefined)transition=tippedAt+fallDebounceSeconds;
    else if(behavior==='falling')return microduckWalkingBatch;
    else return 1;
    // Keep the first tick that can switch motion in the ordinary one-tick path.
    return Math.floor((transition-from-1e-9)/microduckDt);
  }
  function tick(){
    if(preparing||failure||!stepping()||requests.length>1)return;
    const inFlight=requests[0];
    if(requestedServo!==undefined){
      if(inFlight)return;
      const enabled=requestedServo;
      requestedServo=undefined;modeError=undefined;
      if(enabled!==Boolean(state.positionServo)){send({positionServo:enabled});return;}
    }
    const manualDrive=!ride&&!ropeOffer&&behavior==='walk'&&!controller&&tippedAt===undefined&&!requestedAction;
    // Queue one continuation while the worker finishes the current drive batch.
    // Wait until at most two steps remain, then reserve under the same clock limit.
    if(inFlight&&(!manualDrive||inFlight.endsAt===undefined||inFlight.endsAt-state.time>2*microduckDt+1e-9))return;
    const now=performance.now();
    if(!ride&&now<next){
      if(deadlineTimer===undefined)deadlineTimer=setTimeout(()=>{
        deadlineTimer=undefined;tick();
      },next-now);
      return;
    }
    const action=requestedAction;
    requestedAction=undefined;
    if(action==='rollers'){
      if(behavior!=='walk'||tippedAt!==undefined||state.rig[11]<.85)return;
      modeError=undefined;
      if(state.rollers){send({rollers:false});return;}
      preparing=true;
      robot.prepareRollers(signal).then(()=>{if(!signal.aborted)send({rollers:true});}).catch(error=>{
        if(!signal.aborted)modeError=error.message;
      }).finally(()=>{preparing=false;});
      return;
    }
    const from=inFlight?.endsAt??state.time;
    if(ride&&from+microduckDt>ride.start+ride.time-ride.flightStart+1e-8)return;
    if(pickAt!==undefined&&pickPhase()>=.7){pickAt=undefined;touchGrab=false;}
    if(!ride&&ropeReady&&!state.rollers&&(controller||touchGrab)&&pickAt===undefined&&behavior==='walk'&&speed<.06)pickAt=state.time;
    if(!ride&&mayStep&&!mayStep(from+microduckDt,clockRate>1?tick:undefined)){
      requestedAction=action;
      return;
    }
    if(action==='sit'){
      if(behavior==='walk'&&tippedAt===undefined)enter(state.rollers?'crouch':'balance');
      else if(behavior==='sit'||behavior==='balance')enter('rise');
      else if(behavior==='down')enter('settle');
    }else if(!state.rollers&&(action==='kick'||action==='kickLeft'||action==='kickRight')&&behavior==='walk'&&tippedAt===undefined){
      if(action!=='kick')kick=action;
      enter('kick');
    }
    const motion=pickAt!==undefined?'pick':ride?'hang':behavior==='kick'?kick:behaviorMotions[behavior]??'walk';
    const phase=(state.time-behaviorStart)*2*Math.PI/5;
    const twist=pickAt!==undefined?[Math.cos(2*Math.PI*pickPhase()),Math.sin(2*Math.PI*pickPhase()),0]:ride?[0,0,0]:behavior==='walk'&&tippedAt===undefined?walkTwist():behavior==='crouch'?[Math.cos(phase),Math.sin(phase),0]:
      [Number(behavior==='sit'),0,0];
    let steps=1;
    let probeBatch=false;
    if(clockRate>1){
      let limit=1;
      if(manualDrive)limit=microduckWalkingBatch;
      else if(!inFlight&&!ride&&!ropeOffer&&!controller&&!action&&!state.rollers&&pickAt===undefined){
        const clearance=top+state.rig[2]-water(subject.position.x,subject.position.y);
        probeBatch=state.hasWaterProbe&&waterSnapshot!==undefined&&
          (behavior==='wet'||clearance<=microduckRecoveryWaterClearance);
        if(behavior==='wet'){
          if(probeBatch)limit=microduckWalkingBatch;
        }else if(probeBatch||clearance>microduckRecoveryWaterClearance){
          limit=Math.min(microduckWalkingBatch,recoveryBatchLimit(from));
        }
      }
      // Terrain and obstacles still use every committed pose in the worker.
      while(steps<limit&&(!mayStep||mayStep(from+(steps+1)*microduckDt)))steps++;
    }
    const endsAt=from+steps*microduckDt;
    const recovery=steps>1&&!manualDrive?behavior:undefined;
    const snapshot=probeBatch&&steps>1?waterSnapshot(subject.position.x,subject.position.y):undefined;
    send({twist,motion,steps,recovery,waterSnapshot:snapshot,continueAt:inFlight?from:undefined},manualDrive||recovery?endsAt:undefined);
    const period=1000*microduckDt/clockRate;
    // Keep a short backlog across late browser callbacks during accelerated playback.
    const catchUp=clockRate>1&&next>0?1000*offlineCatchUpSeconds:period;
    next=Math.max(now-catchUp,next)+steps*period;
  }
}
