import {flightPhases,taxiHandle} from './rdd2-patrol.mjs';
import {registerModelContacts} from './model-contacts.mjs';
import {addSpawnedModel} from './model-spawn.mjs';
import {createProfiledWorker} from './worker-profile.mjs';
import {deckTwist} from './deck-traffic.mjs';
import {sailboatMesh,observeBoat,sailingRigFields} from './board/boat.mjs';
import {readSailPanels,sailPanelFields} from './board/sail-battens.mjs';
import {loadInstance} from './fmi3/instance.mjs';
import {loadVehicleShell,vehicleShell} from './vehicle-assets.mjs';
import {cabinCruiser} from './motorboat.mjs';
import {remoteDroneMesh} from './drone.mjs';
import {hobieControllers} from './hobie-race-policies.mjs';
import {vehicleCatalog} from './vehicle-catalog.mjs';
import {nextFleetStart} from './npc-hobie-race.mjs';
import {npcVesselId,surfacePatrol} from './npc-room.mjs';
import {drawRacerFrame,racerFrameSize} from './npc-sailing-frame.mjs';
import {raceBuoyPositions,raceCourseFrame,raceCoursePoints,raceGateEnds} from './regatta.mjs';
import {courseInputs} from './race-course.mjs';
import {startGate} from './sailing-start.mjs';
import {sailContactSlots,drawSailContact,sailCollisionRank,rigCapsuleValues} from './sail-contact-data.mjs';

// Non-racing patrols remain on the common sea clock.
const darkLamps=[0,0,0,0],contactClass=[undefined,1,0,2];
const distantRigPeriod=100,detailedRigDistance=18;
const contactType=hull=>hull===3?2:hull===1?1:0;

function updateSurfacePatrol(entry,frame){
  if(!frame){entry.patrol=undefined;return;}
  const [angle,east,north,heading,speed,orbit,ve,vn,yawRate]=frame;
  entry.patrol={angle,east,north,heading,speed,orbit,ve,vn,yawRate};
}

function dispose(group){
  group.removeFromParent();
  const geometries=new Set(),materials=new Set(),textures=new Set();
  group.traverse(obj=>{
    if(obj.userData.sharedVehicleAsset)return;
    if(obj.geometry)geometries.add(obj.geometry);
    for(const material of [].concat(obj.material??[])){
      materials.add(material);
      for(const property of Object.values(material))if(property?.isTexture)textures.add(property);
    }
  });
  for(const resource of [...geometries,...materials,...textures])resource.dispose();
}

export function vesselTraffic(T,scene,surface,windAt,race,room,onError,onFinish,incidentSea,fleetNumber,diagnostics){
  const craft=new Map(),sailRigs=new Map(),wind=new T.Vector2(),contacts=new Float64Array(45),tilts=new Float64Array(10);
  const cruisers=[];
  const planners=new Map(),slowBatches=new Map();
  let plannerSession,visualQueue=Promise.resolve();
  function stopWorker(slot,planner){
    clearTimeout(planner.timer);
    planner.worker.terminate();
    planners.delete(slot);
  }
  function stopPlanner(){
    for(const [slot,planner] of planners)stopWorker(slot,planner);
    slowBatches.clear();
  }
  function removeSlowVessel(row,reason){
    if(plannerSession===room.session&&room.removeVessel(row))
      onError(Error('Removed '+vehicleCatalog[row.kind].label+' NPC · '+reason));
  }
  function createPlanner(slot,name){
    const worker=createProfiledWorker(new URL('./npc-sailing-worker.mjs',import.meta.url),'Hobie 16',name);
    const planner={worker,awaiting:false,time:undefined};
    const fail=error=>{
      if(planners.get(slot)!==planner)return;
      stopWorker(slot,planner);
      const row=planner.vessels?.get(planner.current);
      if(row)removeSlowVessel(row,error.message);
      else onError(error);
    };
    planner.armTimeout=()=>{
      clearTimeout(planner.timer);
      const deadline=performance.now()+15000;
      planner.timer=setTimeout(()=>{
        // Background tabs and a delayed main thread cannot reliably time a worker.
        if(document.hidden||performance.now()-deadline>2000){planner.armTimeout();return;}
        fail(Error('physics worker stopped responding'));
      },15000);
    };
    worker.onmessage=({data})=>{
      if(planners.get(slot)!==planner)return;
      if(!room.host||plannerSession!==room.session){stopWorker(slot,planner);return;}
      if(data.started!==undefined){
        planner.current=data.started;
        planner.armTimeout();
        return;
      }
      if(data.error){fail(Error(data.error));return;}
      clearTimeout(planner.timer);
      planner.awaiting=false;
      planner.current=undefined;
      const endMs=data.profile?performance.now():0;
      let slowest;
      const frames=[];
      for(const {computeMs,timing,...frame} of data.frames){
        const row=planner.vessels.get(frame.id);
        if(!room.habitat.vessels.includes(row))continue;
        if(data.profile&&computeMs>(slowest?.computeMs??0))slowest={id:frame.id,controller:row.controller??'vmg',computeMs,timing};
        const slow=computeMs>250?(slowBatches.get(frame.id)??0)+1:0;
        slowBatches.set(frame.id,slow);
        if(slow>=8)removeSlowVessel(row,'physics exceeded its step budget repeatedly');
        else frames.push(frame);
      }
      if(frames.length)room.publishVessels(frames);
      if(data.profile&&diagnostics?.active()){
        const {started,ended,startupMs}=data.profile;
        diagnostics.record({type:'npc-batch',endMs,workerMs:ended-started,wallMs:endMs-planner.sentAt,
          requestMs:Math.max(0,started-performance.timeOrigin-planner.sentAt),
          replyMs:Math.max(0,performance.timeOrigin+endMs-ended),
          publishMs:performance.now()-endMs,startupMs,simulatedMs:planner.simulatedMs,
          racers:data.frames.length,workers:planners.size,slowest});
      }
    };
    worker.onerror=event=>fail(Error(event.message));
    planners.set(slot,planner);
    return planner;
  }
  addEventListener('pagehide',stopPlanner,{once:true});
  function stepPilots(rows,utc,time,nearby){
    if(!room.host||!rows.some(row=>row.kind==='hobie')){
      if(planners.size)stopPlanner();
      return;
    }
    if(plannerSession!==room.session){stopPlanner();plannerSession=room.session;}
    const active=new Set(rows.flatMap((row,index)=>row.kind==='hobie'?[craft.get('npc-'+(index+1)).pilotId]:[]));
    if(active.size===planners.size&&[...active].every(id=>{
      const planner=planners.get(id);
      return planner&&(planner.awaiting||time-planner.time+1e-7<.10);
    }))return;
    const sea=incidentSea?.();
    const courseGateEnds=raceGateEnds(race),raceDefinition=room.habitat.raceCourse;
    const prevailing=race.get('windBearing'),upwind=raceDefinition?
      Math.atan2(courseGateEnds[2]-courseGateEnds[0],courseGateEnds[1]-courseGateEnds[3]):prevailing+Math.PI;
    const course=[Math.cos(upwind),Math.sin(upwind)];
    const side=[-course[1],course[0]],groups=new Map(),traffic=[],vessels=new Map();
    function contact(id,pose,tilt,rig){traffic.push({id,pose,tilt,rig});}
    const [z,roll,pitch]=race.get('launchPose');
    const deck=race.get('deckState'),coursePoints=raceCoursePoints(race);
    const raceInputs=courseInputs(raceDefinition),courseFrame=raceCourseFrame(race);
    contact('committee',[1,deck[0],deck[1],deck[3],deck[6],deck[7],deck[11],z,3],[roll,-pitch]);
    for(const row of nearby)contact(row.id,[1+(row.rank??0),row.x,row.y,row.yaw,row.ve,row.vn,row.yawRate??0,row.z,contactType(row.hull)],[row.heel??0,row.pitch??0],row.rig);
    rows.forEach((row,index)=>{
      const key='npc-'+(index+1),entry=craft.get(key);
      if(row.kind==='hobie'){
        const previous=room.vesselFrames.get(entry.pilotId);
        const raceStart=row.raceAt??entry.raceAt;
        const lane=row.lane===undefined?[0,-13,13,-26,26][index]:-26+13*row.lane;
        const remaining=raceStart-utc,approach=remaining>40?42:Math.min(32,Math.max(9,remaining*2));
        const heading=upwind+1.04;
        const east=previous?.[0]??row.patrolPose?.[0]??((courseGateEnds[0]+courseGateEnds[2])/2+side[0]*lane-approach*Math.cos(heading));
        const north=previous?.[1]??row.patrolPose?.[1]??((courseGateEnds[1]+courseGateEnds[3])/2+side[1]*lane-approach*Math.sin(heading));
        windAt(east,north,wind);
        const yaw=previous?.[3]??row.patrolPose?.[3]??heading,dx=Math.cos(yaw),dy=Math.sin(yaw);
        const seaRoll=sea?0:Math.atan((surface(east-dy,north+dx)-surface(east+dy,north-dx))*.5);
        const seaPitch=sea?0:-Math.atan((surface(east+dx,north+dy)-surface(east-dx,north-dy))*.5);
        const slot=entry.pilotId;
        vessels.set(entry.pilotId,row);
        if(!groups.has(slot))groups.set(slot,[]);
        groups.get(slot).push({id:entry.pilotId,controller:row.controller??'vmg',weights:row.weights,raceStart,water:sea?.tide??surface(east,north),roll:seaRoll,pitch:seaPitch,wind:[wind.x,wind.y],
          initial:{...startGate,prevailing,lane,initialEast:east,initialNorth:north,initialHeading:yaw,initialSpeed:previous?.[4]??row.patrolPose?.[4]??2.1,initialPenalty:previous?.[12]??0}});
        if(previous)contact(entry.pilotId,[1+sailCollisionRank(entry.pilotId),east,north,previous[3],previous[5],previous[6],previous[7],previous[2],1],previous.slice(18,20),
          room.vesselRigContacts.get(entry.pilotId));
      }else{
        const offset=index*9;
        if(contacts[offset]>.5)contact(key,Array.from(contacts.slice(offset,offset+9)),Array.from(tilts.slice(index*2,index*2+2)));
      }
    });
    for(const [slot,planner] of planners){
      if(!groups.has(slot)){stopWorker(slot,planner);slowBatches.delete(slot);}
    }
    for(const [slot,racers] of groups){
      const row=vessels.get(slot),number=fleetNumber('npc-'+(rows.indexOf(row)+1));
      const name='Hobie 16 #'+number+' · '+(row.policyName??hobieControllers[row.controller??'vmg']);
      const planner=planners.get(slot)??createPlanner(slot,name);
      planner.worker.setProfileName(name);
      if(planner.awaiting)continue;
      planner.time??=time-.10;
      // Advance to the same clock without dropping ticks when one reply is
      // briefly late. Bound catch-up batches so a slow browser can recover.
      planner.time=Math.max(planner.time,time-.35);
      const step=Math.min(2,Math.floor((time-planner.time+1e-7)/.05));
      if(step<2)continue;
      planner.time+=.05*step;
      planner.awaiting=true;
      planner.vessels=vessels;
      planner.armTimeout();
      const profile=Boolean(diagnostics?.active());
      if(profile){planner.sentAt=performance.now();planner.simulatedMs=step*50;}
      planner.worker.postMessage({racers,utc:utc-(time-planner.time),step,traffic,sea,coursePoints,courseGateEnds,raceInputs,courseFrame,profile});
    }
  }
  function rig(kind){
    if(!sailRigs.has(kind)){
      const cat=kind==='hobie',shell=vehicleCatalog[kind].asset;
      const loading=Promise.all([loadVehicleShell(shell),loadInstance(cat?'Hobie16':'Sailboat',{
        windEast:0,windNorth:8})]).then(([,model])=>{
          try{
            const panels=cat?readSailPanels(model):null;
            const geometry={mastRotation:cat&&model.has('mastRotation')?model.get('mastRotation'):undefined,
              rig:cat?model.getMany(sailingRigFields):null,
              forestay:cat&&model.has('forestayPath')?model.get('forestayPath'):null,
              cloth:panels?model.getMany(sailPanelFields.map(fields=>fields[3])):null};
            const [axisX,axisZ,trim]=model.getMany(['axisX','axisZ','trim']);
            const axes=axisX.map((x,i)=>new T.Vector3(x,0,axisZ[i]).normalize());
            return {state:observeBoat(model),foilX:model.get('foilX')[0],panels,geometry,axes,trim,
              stays:cat?model.get('stayPath'):null};
          }finally{model.close();}
        });
      sailRigs.set(kind,loading);
      loading.catch(()=>sailRigs.delete(kind));
    }
    return sailRigs.get(kind);
  }
  function queueSailingVisual(create){
    const visual=visualQueue.then(create);
    // Give rendering and physics replies a frame between expensive mesh builds.
    visualQueue=visual.then(pauseAfterBuild,pauseAfterBuild);
    return visual;
  }
  function pauseAfterBuild(){return new Promise(resolve=>setTimeout(resolve,34));}
  async function load(kind,stillPresent){
    if(kind==='motorboat'){
      const cruiser=cabinCruiser(T);
      return {group:cruiser.group,cruiser,animate:(t,speed)=>cruiser.update(t,speed*240,.06,darkLamps),
        dispose:()=>{cruiser.group.removeFromParent();cruiser.dispose();}};
    }
    if(kind==='drone'){
      const group=await remoteDroneMesh(T);
      const rotors=Array.from({length:4},(_,i)=>group.getObjectByName('RDD2 rotor '+i));
      const hanger=new T.Group();group.add(hanger);
      const cord=new T.MeshStandardMaterial({color:0xf5ab43}),handle=new T.MeshStandardMaterial({color:0xffdc66});
      const links=Array.from({length:9},(_,i)=>{
        const radius=i===8?taxiHandle.radius:.003;
        const part=new T.Mesh(new T.CylinderGeometry(radius,radius,1,8),i===8?handle:cord);
        hanger.add(part);return part;
      });
      const a=new T.Vector3(),b=new T.Vector3(),axis=new T.Vector3(),up=new T.Vector3(0,1,0),crossbar=new T.Vector3();
      function span(part,from,to){axis.subVectors(to,from);part.scale.y=axis.length();
        part.position.copy(from).lerp(to,.5);part.quaternion.setFromUnitVectors(up,axis.normalize());}
      const rotorSpeeds=new Float64Array(4);
      let lastTime;
      return {group,rotorSpeeds,animate(t,speed,heading,flight){
        const omega=flight.motor??0,dt=Math.max(0,Math.min(.12,t-(lastTime??t)));lastTime=t;
        rotorSpeeds.fill(omega);
        rotors.forEach((rotor,i)=>{rotor.rotation.z+=(i%2?-1:1)*Math.min(27,omega)*dt;});
        hanger.visible=flight.rope>.04&&!!flight.nodes;if(!hanger.visible)return;
        hanger.quaternion.copy(group.quaternion).invert();
        a.set(0,0,0);
        for(let i=0;i<6;i++){
          b.fromArray(flight.nodes,i*6);
          if(i===5)b.z+=taxiHandle.bridleHeight;
          span(links[i],a,b);a.copy(b);
        }
        crossbar.fromArray(flight.handleAxis??[1,0,0]).multiplyScalar(taxiHandle.halfWidth);
        b.fromArray(flight.nodes,30).sub(crossbar);span(links[6],a,b);
        b.add(crossbar).add(crossbar);span(links[7],a,b);
        a.copy(b).sub(crossbar).sub(crossbar);span(links[8],a,b);
      }};
    }
    if(kind==='sub'){
      const shell=vehicleCatalog[kind].asset;
      await loadVehicleShell(shell);
      return {group:surveyVehicle(T,vehicleShell(shell))};
    }
    const {state,foilX,panels,geometry,axes,trim,stays}=await rig(kind);
    const boat=await queueSailingVisual(()=>{
      if(!stillPresent())return;
      const profile=diagnostics?.active(),started=profile?performance.now():0;
      const visual=sailboatMesh(T,kind==='hobie',foilX,panels);
      visual.update(state,null,null,null,null,null,stays,0,geometry);
      if(profile){
        const endMs=performance.now();
        diagnostics.record({type:'npc-model-build',endMs,buildMs:endMs-started,kind});
      }
      return visual;
    });
    if(!boat)return;
    if(kind==='hobie')return {group:boat.group,boat};
    const pivots=boat.inspection.sails.map(sail=>sail.pivot);
    const orientations=pivots.map(pivot=>pivot.quaternion.clone());
    return {group:boat.group,animate(t,speed,heading){
      const {x,y}=boat.group.position;
      windAt(x,y,wind);
      const lateral=wind.y*Math.cos(heading)-wind.x*Math.sin(heading);
      const along=wind.x*Math.cos(heading)+wind.y*Math.sin(heading)-speed;
      const apparent=Math.atan2(-lateral,-along);
      const angles=[T.MathUtils.clamp(apparent*.55,-1.1,1.1),T.MathUtils.clamp(apparent*.42,-.75,.75)];
      pivots.forEach((pivot,i)=>pivot.quaternion.setFromAxisAngle(axes[i],angles[i]-trim[i]).multiply(orientations[i]));
    }};
  }
  function begin(row,id,index,utc){
    const entry={kind:row.kind,started:row.started,raceId:row.raceId,
      raceAt:row.raceAt??nextFleetStart(utc,race.get('countdown')),
      pilotId:npcVesselId(row,index)};
    craft.set(id,entry);
    load(row.kind,()=>craft.get(id)===entry).then(visual=>{
      if(!visual)return;
      if(craft.get(id)!==entry){(visual.dispose??(()=>dispose(visual.group)))();return;}
      entry.visual=visual;visual.group.name=vehicleCatalog[row.kind].label+' NPC';addSpawnedModel(scene,visual.group);
      bindContacts(entry);
    }).catch(error=>{
      if(craft.get(id)===entry)onError(error);
    });
    return entry;
  }
  function bindContacts(entry){
    entry.dropContacts?.();
    if(entry.kind!=='hobie')return;
    const frame=entry.visual.group;
    entry.dropContacts=registerModelContacts(scene,frame,{frame,center:frame.position,radius:10,
      capsules:()=>room.vesselRigContacts.get(entry.pilotId)?.slice(0,rigCapsuleValues)});
  }
  const remove=(id,entry)=>{
    entry.dropContacts?.();
    if(entry.riders){entry.retired=true;}else entry.worker?.terminate();
    const visual=entry.visual;
    if(visual)for(const passenger of [...visual.group.children])if(passenger.userData.taxiPassenger)scene.attach(passenger);
    if(visual)(visual.dispose??(()=>dispose(visual.group)))();
    craft.delete(id);
  };
  function attachView(bindings){
    ({scene,surface,windAt,race,incidentSea,onError,onFinish,diagnostics}=bindings);
    for(const entry of craft.values())if(entry.visual){scene.add(entry.visual.group);bindContacts(entry);}
  }
  const matches=(entry,row)=>Boolean(entry&&row&&row.started===entry.started&&row.kind===entry.kind&&row.raceId===entry.raceId);
  const droneAudio=[],droneWakes=[],droneContactRows=[],deckRows=[],observations=[];
  const contactRigs=sailContactSlots(6);
  const hobieContactIds=new Array(5),hobieContactFrames=new Array(5);
  function refreshHobieContacts(rows){
    let changed=false;
    for(let i=0;i<hobieContactIds.length;i++){
      const row=rows[i],entry=craft.get('npc-'+(i+1));
      const id=row?.kind==='hobie'&&matches(entry,row)?entry.pilotId:undefined;
      const state=room.vesselFrames.get(id);
      if(id===hobieContactIds[i]&&state===hobieContactFrames[i])continue;
      hobieContactIds[i]=id;hobieContactFrames[i]=state;changed=true;
      if(state){
        contacts.set([1+sailCollisionRank(id),state[0],state[1],state[3],state[5],state[6],state[7],state[2],1],i*9);
        tilts.set([state[18],state[19]],i*2);
      }else{
        contacts.fill(0,i*9,(i+1)*9);
        tilts.fill(0,i*2,(i+1)*2);
      }
      contactRigs.set(i,state?room.vesselRigContacts.get(id):undefined);
    }
    return changed;
  }
  function patrolContacts(id,east,north,nearby){
    const found=[...nearby];
    for(const [key,entry] of craft){
      if(key===id)continue;
      const racer=room.vesselFrames.get(entry.pilotId);
      const patrol=room.surfacePatrols.get(entry.pilotId);
      if(racer&&entry.kind==='hobie')
        found.push({x:racer[0],y:racer[1],yaw:racer[3],ve:racer[5],vn:racer[6],hull:1});
      if(patrol&&surfacePatrol(entry))
        found.push({x:patrol[1],y:patrol[2],yaw:patrol[3],ve:patrol[6],vn:patrol[7],hull:entry.kind==='motorboat'?3:2});
    }
    const deck=race.get('deckState');
    found.push({x:deck[0],y:deck[1],yaw:deck[3],ve:deck[6],vn:deck[7],markClass:3});
    for(const [x,y] of raceBuoyPositions(race))found.push({x,y,yaw:0,ve:0,vn:0,markClass:4});
    const traffic=new Float64Array(14*9);
    found.map(actor=>({actor,range:(actor.x-east)**2+(actor.y-north)**2}))
      .sort((a,b)=>a.range-b.range).slice(0,14).forEach(({actor},i)=>{
        traffic.set([1,actor.x,actor.y,actor.yaw,actor.ve,actor.vn,0,0,actor.markClass??contactType(actor.hull)],i*9);
      });
    return traffic;
  }
  return {contacts,tilts,contactRigs,refreshHobieContacts,cruisers,observations,droneAudio,droneWakes,droneContactRows,deckRows,attachView,
    drawRigContacts(painter){
      for(const entry of craft.values())drawSailContact(painter,entry.visual?.group,room.vesselRigContacts.get(entry.pilotId));
    },
    draw(rows,time,utc,displayUtc,nearby,trackDecks=false,showTelltales=true,cameraPosition,flightScene){
    observations.length=0;contacts.fill(0);tilts.fill(0);contactRigs.clear();cruisers.length=0;droneAudio.length=0;droneWakes.length=0;droneContactRows.length=0;deckRows.length=0;
    hobieContactIds.fill(undefined);hobieContactFrames.fill(undefined);
    const localHull=nearby.find(actor=>actor.id==='local');
    for(const [id,entry] of craft){
      const row=rows[Number(id.slice(4))-1];
      if(!matches(entry,row))remove(id,entry);
    }
    for(const [i,row] of rows.entries()){
      const id='npc-'+(i+1),entry=craft.get(id)??begin(row,id,i,utc),visual=entry.visual;
      let east,north,speed,heading,orbit,height,angle;
      if(row.kind==='hobie'){
        visual?.boat.setSailNumber(fleetNumber(id));
        if(row.raceAt!==undefined)entry.raceAt=row.raceAt;
        const snapshot=room.vesselFrames.get(entry.pilotId);
        if(!snapshot){
          if(visual)visual.group.visible=false;
          continue;
        }
        if(snapshot!==entry.snapshot){
          entry.prior??=new Float64Array(racerFrameSize);
          entry.shown??=Float64Array.from(snapshot);
          entry.prior.set(entry.shown);
          const interval=entry.received===undefined?.10:Math.max(.08,Math.min(.55,displayUtc-entry.received));
          entry.interval=entry.interval===undefined?interval:.35*entry.interval+.65*interval;
          entry.snapshot=snapshot;entry.received=displayUtc;
          const mastRotation=room.vesselMastRotations.get(entry.pilotId);
          if(mastRotation!==undefined){
            entry.previousMastRotation=entry.mastRotation??mastRotation;
            entry.nextMastRotation=mastRotation;
          }
          const forestay=room.vesselForestays.get(entry.pilotId);
          if(forestay){
            entry.forestay??=Float64Array.from(forestay);
            entry.previousForestay=entry.forestay.slice();
            entry.nextForestay=forestay;
          }
        }
        if(visual)visual.group.visible=true;
        const age=Math.max(0,displayUtc-entry.received);
        const range=localHull?Math.hypot(localHull.x-snapshot[0],localHull.y-snapshot[1]):Infinity;
        // At contact range the player must see the same measured hull pose
        // the solver uses. Blend back to buffered presentation at a distance.
        const contactBlend=1-T.MathUtils.smoothstep(range,5.8,9);
        const blend=Math.max(contactBlend,Math.min(1,age/entry.interval));
        const lead=(1-contactBlend)*Math.min(.18,Math.max(0,age-entry.interval));
        const [stage,elapsed,lapTime,heatStart,penalty,turnDegrees]=snapshot.slice(8,14);
        const status={stage,elapsed,lapTime,heatStart,penalty,turnDegrees,east:snapshot[0],north:snapshot[1]};
        entry.raceStatus=status;
        if(stage===5&&lapTime>0&&heatStart!==entry.finishedHeat){
          entry.finishedHeat=heatStart;
          onFinish(i+1,row,status);
        }
        if(visual){
          const detailed=!cameraPosition||Math.hypot(cameraPosition.x-snapshot[0],cameraPosition.y-snapshot[1],
            cameraPosition.z-snapshot[2])<=detailedRigDistance;
          const frameMs=displayUtc*1000;
          // Offset distant boats so their cloth, lines and fittings are not
          // all rebuilt on the same display frame after each network batch.
          const slot=Math.floor((frameMs+i*25)/distantRigPeriod);
          const updateRig=detailed||entry.rigSlot!==slot;
          entry.rigSlot=slot;
          if(updateRig&&entry.nextForestay)for(let i=0;i<9;i++){
            const from=entry.previousForestay[i];
            entry.forestay[i]=from+blend*(entry.nextForestay[i]-from);
          }
          if(updateRig&&entry.nextMastRotation!==undefined)
            entry.mastRotation=entry.previousMastRotation+blend*(entry.nextMastRotation-entry.previousMastRotation);
          const state=drawRacerFrame(visual.boat,entry.prior,snapshot,blend,time,entry.shown,entry.forestay,lead,
            entry.mastRotation,showTelltales&&detailed,updateRig);
          if(trackDecks&&age<.65){
            const pose=[state[0],state[1],state[3],state[2],state[4],-state[5]];
            const frame=values=>[values[0],values[1],values[2],values[3],values[18],-values[19]];
            const twist=deckTwist(pose,frame(entry.prior),frame(snapshot),entry.interval,[snapshot[5],snapshot[6],snapshot[7]]);
            deckRows.push([1,1,...pose,...twist]);
          }
          visual.group.userData.orbitDistance=12;
        }
        observations.push({id,kind:row.kind,hull:1,x:snapshot[0],y:snapshot[1],z:snapshot[2],yaw:snapshot[3],
          ve:snapshot[5],vn:snapshot[6],yawRate:snapshot[7],heel:snapshot[18],pitch:snapshot[19]});
        continue;
      }else{
        const name=vehicleCatalog[row.kind].label+' #'+fleetNumber(id)+' · Autonomous patrol';
        const aircraft=row.kind==='drone',surfaceBoat=surfacePatrol(row);
        const flightId=aircraft?row.raceId??entry.pilotId:undefined;
        const patrolId=surfaceBoat?entry.pilotId:undefined;
        if((aircraft||surfaceBoat)&&!room.host){
          if(entry.worker){entry.worker.terminate();entry.worker=undefined;entry.pending=false;entry.failed=false;}
          if(aircraft)entry.patrol=room.flights.get(flightId);
          if(surfaceBoat)updateSurfacePatrol(entry,room.surfacePatrols.get(patrolId));
        }else{
          if(!entry.worker){
            entry.worker=createProfiledWorker(new URL('./vessel-patrol-worker.mjs',import.meta.url),vehicleCatalog[row.kind].label,name);
            entry.worker.onmessage=({data})=>{
              if(data.passengerDetached){entry.riders--;if(!entry.riders&&entry.retired)entry.worker.terminate();return;}
              entry.pending=false;
              if(surfaceBoat){
                updateSurfacePatrol(entry,data.surface);
                room.publishSurfacePatrol(patrolId,data.surface);
              }else entry.patrol=data;
              if(aircraft&&room.host)room.publishFlight(flightId,data);};
            entry.worker.onerror=e=>{entry.failed=true;onError(Error(name+' · '+e.message));};
          }
          entry.worker.setProfileName(name);
          if(!entry.pending&&!entry.failed&&(entry.patrolTime===undefined||time-entry.patrolTime>=(surfaceBoat ? .10 : 1e-8))){
            const budgetMs=entry.patrolTime===undefined?undefined:(time-entry.patrolTime)*1000;
            entry.pending=true;entry.patrolTime=time;
            const navigation=surfaceBoat?{
              traffic:patrolContacts(id,entry.patrol?.east??row.patrolPose?.[0]??0,entry.patrol?.north??row.patrolPose?.[1]??0,nearby),
              upwind:race.get('windBearing')+Math.PI,resume:room.surfacePatrols.get(patrolId)}:{};
            entry.worker.postMessage({row:{kind:row.kind,started:row.started,phase:row.phase,patrol:row.patrol,
              patrolSlot:row.patrolSlot,patrolPose:row.patrolPose},index:i,time,budgetMs,...navigation,
              flight:aircraft?{...flightScene(entry.pilotId),resume:room.flights.get(flightId)}:undefined});
          }
        }
        if(!entry.patrol)continue;
        ({angle,east,north,height,heading,speed,orbit}=entry.patrol);
      }
      let z=height,roll=entry.patrol.roll??0,pitch=entry.patrol.pitch??0;
      if(height===undefined){
        const dx=Math.cos(heading),dy=Math.sin(heading);
        z=surface(east,north)+.055;
        roll=Math.atan((surface(east-dy,north+dx)-surface(east+dy,north-dx))*.5);
        pitch=-Math.atan((surface(east+dx,north+dy)-surface(east-dx,north-dy))*.5);
      }
      const {a,b,rate}=entry.patrol;
      observations.push({id,kind:row.kind,hull:({sloop:2,motorboat:3})[row.kind]??0,x:east,y:north,z,yaw:heading,
        heel:roll,pitch,ve:entry.patrol.ve??-a*Math.sin(angle)*rate,vn:entry.patrol.vn??b*Math.cos(angle)*rate});
      if(!visual)continue;
      const {peerHullClass,landingDeck}=vehicleCatalog[row.kind].capabilities;
      const shape=contactClass[peerHullClass];
      if(shape!==undefined)contacts.set([1,east,north,heading,entry.patrol.ve??speed*Math.cos(heading),
        entry.patrol.vn??speed*Math.sin(heading),entry.patrol.yawRate??0,z,shape],i*9);
      tilts.set([roll,pitch],2*i);
      if(trackDecks&&landingDeck){
        const pose=[east,north,z,heading,roll,-pitch];
        const twist=deckTwist(pose,entry.deck,pose,time-(entry.deckTime??time));
        deckRows.push([1,peerHullClass,...pose,...twist]);
        entry.deck=pose;entry.deckTime=time;
      }
      if(visual.cruiser)cruisers.push(visual.cruiser);
      visual.group.position.set(east,north,z);
      visual.group.rotation.set(roll,pitch,heading,'ZYX');
      if(row.kind==='drone'){
        const {w,x,y,z:up}=visual.group.quaternion;
        if(entry.patrol.phase>0&&entry.patrol.phase<8)droneWakes.push([2,east,north,z,w,x,y,up,0,0,0,0]);
        droneAudio.push(visual);
        const {ve,vn,vu}=entry.patrol;
        const yawRate=entry.patrol.yawRate??0;
        const motion=[1,east,north,z,w,x,y,up,ve,vn,vu,0,0,yawRate];
        entry.flight=motion;
        droneContactRows.push(motion);
      }
      visual.animate?.(time,speed,heading,entry.patrol);
      visual.group.userData.orbitDistance=orbit;
    }
    refreshHobieContacts(rows);
    stepPilots(rows,utc,time,nearby);
  },flightStatus:id=>{const p=craft.get(id)?.patrol;return p&&flightPhases[p.phase];},
  passengerPort(id){
    const entry=[...craft.values()].find(e=>e.kind==='drone'&&e.pilotId===id);if(!entry)return;
    const {port1,port2}=new MessageChannel();
    if(entry.worker){
      entry.riders=(entry.riders??0)+1;entry.worker.postMessage({passengerPort:port2},[port2]);
    }else{
      // The host owns mission and rope. A remote rider uses a carrier worker on
      // its own device, keeping the full FMU state off the network.
      const replica=createProfiledWorker(new URL('./vessel-patrol-worker.mjs',import.meta.url),'RDD2 passenger','RDD2 · attached MicroDuck');
      replica.onmessage=({data})=>{if(data.passengerDetached)replica.terminate();};
      replica.postMessage({passengerPort:port2},[port2]);
    }
    return port1;
  },
  aircraftGroup(id){for(const e of craft.values())if(e.kind==='drone'&&e.pilotId===id)return e.visual?.group;},
  droneStates(){return [...craft.values()].filter(e=>e.kind==='drone'&&e.patrol).map(e=>({id:e.pilotId,...e.patrol}));},subject:id=>craft.get(id)?.visual?.group,raceStatus:id=>craft.get(id)?.raceStatus,
  ready(id,vessel){
    const entry=craft.get(id);
    return matches(entry,vessel)&&Boolean(entry.visual?.group.visible&&observations.some(row=>row.id===id));
  },
  pose(id,vessel){
    const entry=craft.get(id),group=entry?.visual?.group;
    if(!matches(entry,vessel)||!group?.visible)return;
    const observation=observations.find(row=>row.id===id);
    if(!observation)return;
    const pose={...observation,x:group.position.x,y:group.position.y,z:group.position.z,yaw:group.rotation.z};
    if(entry.flight)pose.flight={
      position:entry.flight.slice(1,4),quaternion:entry.flight.slice(4,8),velocity:entry.flight.slice(8,11),
      angularVelocity:entry.flight.slice(11,14)
    };
    return pose;
  }};
}
