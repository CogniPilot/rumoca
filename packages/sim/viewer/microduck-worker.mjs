import {beginWorkerJob} from './worker-profile.mjs';
import {microduckDt,microduckWalkingBatch,microduckRecoveryWaterClearance} from './microduck-physics.mjs';
import {openMicroduck,preloadMicroduck} from './microduck-runtime.mjs';
import {boardwalkSurfaceFromLayout,microduckSurface,microduckTipped,microduckHasFallSupport,microduckEquipmentFrame,taxiDeckHeight} from './microduck-ground.mjs';
import {islandObstacleInput} from './island-obstacles.mjs';
import './bathymetry.js';

let session,obstacles,rollers=false,positionServo=false,terrain,contactPose,equipment,spawn,boardwalk=false;

function terrainFor({layout,roof,site,top,obstacles,shelfSamples},frame){
  if(shelfSamples)globalThis.harborBed.shelf.samples=shelfSamples;
  const walk=boardwalkSurfaceFromLayout(layout,roof),start=frame.rig.slice(0,2);
  const ground=(x,y,slope)=>globalThis.harborBed.surfaceHeight(x,y,slope);
  let transport;
  const surface=(x,y,z,slope)=>{
    const sample=microduckSurface(walk,ground,site,start,top,x,y,z,slope);
    const deck=taxiDeckHeight(transport?.deck,sample.x,sample.y);
    if(deck!==undefined&&deck>sample.worldHeight&&top+z>=deck-.08){slope?.set(transport.deck.slice(4,6));return {...sample,height:deck-top,worldHeight:deck};}
    return sample;
  };
  const origin={x:site.x-start[0],y:site.y-start[1],z:top};
  const nearby=islandObstacleInput(obstacles,origin);
  return {surface,nearby,get top(){return top;},place(next){
    if(!next)return;
    if(layout.dock&&Number.isFinite(next.dockLevel))layout.dock.level=next.dockLevel;
    const [x,y,z]=next.base;
    origin.x=x;origin.y=y;origin.z=z;
    site.x=start[0]+x;site.y=start[1]+y;top=z;transport=next;
  }};
}

function terrainInputs({surface,nearby,top},{rig,probes,wheelProbe},modelCapsules,equipment,needsPads){
  let pads;
  if(needsPads){
    const padCount=probes.length/3,wheelCount=wheelProbe?.length/3||0;
    pads=new Float64Array(padCount+3*wheelCount);
    for(let j=0;j<probes.length;j+=3)pads[j/3]=surface(probes[j],probes[j+1],probes[j+2]).height-(equipment?.groundHeight??0);
    for(let i=0;i<wheelCount;i++){
      const slopeOffset=padCount+wheelCount+2*i,slope=pads.subarray(slopeOffset,slopeOffset+2);
      const x=wheelProbe[3*i],y=wheelProbe[3*i+1],z=wheelProbe[3*i+2];
      const {height}=surface(x,y,z,slope);
      const intercept=height-slope[0]*x-slope[1]*y;
      pads[padCount+i]=equipment?equipment.localPlane(intercept,slope):intercept;
    }
  }
  const {x,y}=surface(rig[0],rig[1],rig[2]);
  return {pads,nearby:nearby({x,y,z:top+rig[2]+.05},modelCapsules)};
}

function publish(frame){
  if(terrain)contactPose={time:frame.time,rig:frame.rig.slice(0,12),probes:frame.probes.slice(),wheelProbe:frame.wheelProbe?.slice()};
  frame.positionServo=positionServo;
  frame.hasWaterProbe=session.hasWaterProbe&&!equipment;
  self.postMessage(frame,[frame.rig.buffer]);
}
function canContinueWalk({rig}){
  const [x,y,z]=rig;
  return terrain.top+z>0&&!microduckTipped(rig[11],z-terrain.surface(x,y,z).height,true);
}
function canContinueRecovery({rig,soleForces},behavior,water,clearance=microduckRecoveryWaterClearance){
  const [x,y,z]=rig;
  if(z<=water+clearance)return false;
  // These transitions depend on the new pose. Return it before changing motion.
  if(behavior==='walk')return microduckTipped(rig[11],z-terrain.surface(x,y,z).height,true);
  if(behavior==='falling')return !microduckHasFallSupport(z-terrain.surface(x,y,z).height,soleForces);
  return true;
}
let taxiPort,pendingTof;
function callParent(port,message,transfer=[]){
  return new Promise((resolve,reject)=>{
    port.onmessage=({data})=>data.error?reject(Error(data.error)):resolve(data);
    port.postMessage(message,transfer);
  });
}
async function handle(data){
  const nextRollers=data.rollers??rollers,nextServo=data.positionServo??positionServo;
  const switchPlant=nextRollers!==rollers||nextServo!==positionServo;
  try{
    if(data.parentPort){
      const port=data.parentPort;
      try{
        if(taxiPort)throw Error('MicroDuck already has a taxi physics owner');
        const saved=session.checkpoint();
        const {ready}=await callParent(port,{saved,rollers,positionServo,boardwalk,spawn},[saved.plant.bytes.buffer]);
        if(!ready)throw Error('Taxi did not acknowledge the MicroDuck state');
        taxiPort=port;
        self.postMessage({taxiHandoff:'attached',taxiId:data.taxiId});
      }catch(error){port.close();throw error;}
      return;
    }
    if(data.detachParent){
      if(taxiPort){
        const {saved}=await callParent(taxiPort,{detach:true});
        session.restore(saved);
        if(pendingTof)session.setTof(pendingTof);
        const {released}=await callParent(taxiPort,{release:true});
        if(!released)throw Error('Taxi did not release the MicroDuck state');
        pendingTof=undefined;
        taxiPort.close();taxiPort=undefined;
      }
      self.postMessage({taxiHandoff:'detached',taxiId:data.taxiId});
      return;
    }
    if(data.tof){if(taxiPort)pendingTof=data.tof;else session?.setTof(data.tof);return;}
    if(!session||switchPlant){
      if(data.terrain){
        spawn={site:{...data.terrain.site},top:data.terrain.top};
        boardwalk=data.boardwalk===true;
      }
      const next=await openMicroduck(true,nextRollers,nextServo,{spawn,boardwalk});
      let registration;
      try{
        const nextFrame=next.frame();
        registration=contactPose&&terrain?microduckEquipmentFrame(contactPose,nextFrame,terrain.surface(...contactPose.rig.subarray(0,3)).height):undefined;
        if(obstacles)next.setObstacles(registration?registration.obstacles(obstacles):obstacles);
      }catch(error){next.close();throw error;}
      session?.close();
      equipment=registration;
      session=next;
      rollers=nextRollers;positionServo=nextServo;
    }
    if(data.twist){
      terrain?.place(data.transport);
      if(data.wind){
        equipment?.vectorToLocal(data.wind);
        session.setWind(data.wind);
      }
      const recoveryWater=data.recovery?data.environment[7]:undefined;
      const probe=Boolean(data.waterSnapshot&&data.environment&&terrain&&!equipment&&!taxiPort&&session.hasWaterProbe);
      let sampledWater;
      if(data.environment){
        const v=data.environment;
        equipment?.pointToLocal(v.subarray(1,4));equipment?.vectorToLocal(v.subarray(4,7));
        v[7]-=equipment?.groundHeight??0;equipment?.vectorToLocal(v.subarray(8,11));
        if(probe){
          // Hold the world snapshot across the batch and sample at each committed pose.
          session.setWaterSnapshot(data.waterSnapshot,data.transport.base);
          sampledWater=session.sampleWater();
        }else if(!taxiPort)session.setEnvironment(v);
      }
      const steps=data.steps??1;
      if(!Number.isSafeInteger(steps)||steps<1||steps>microduckWalkingBatch||steps>1&&!terrain)throw Error('Invalid MicroDuck batch length');
      if(data.continueAt!==undefined&&(!terrain||!(Math.abs(contactPose.time-data.continueAt)<=1e-9)||!canContinueWalk(contactPose))){
        self.postMessage({skipped:true});
        return;
      }
      for(let i=0;i<steps;i++){
        const job=beginWorkerJob(data.motion??'walk',microduckDt*1000);
        try{
          const start=performance.now(),inputs=terrain?terrainInputs(terrain,contactPose,data.modelCapsules,equipment,
            !!taxiPort||session.needsGroundInputs):null;
          const nearby=inputs?.nearby??data.obstacles;
          if(nearby){obstacles=nearby;session.setObstacles(equipment?equipment.obstacles(obstacles):obstacles);}
          if(probe){
            if(sampledWater!==undefined)data.environment[7]=sampledWater;
            session.setEnvironment(data.environment);
          }
          job?.phase('Terrain and obstacle inputs', 'input');
          const pads=inputs?.pads??data.heights;
          const frame=taxiPort?(await callParent(taxiPort,{environment:data.environment,obstacles:equipment?equipment.obstacles(obstacles):obstacles,
            twist:data.twist,pads,motion:data.motion,tof:pendingTof})).frame:await session.advance(data.twist,pads,data.motion,job);
          pendingTof=undefined;
          equipment?.place(frame);
          job?.phase('Pose readback', 'io');
          if(probe){
            sampledWater=session.sampleWater();
            if(sampledWater!==undefined)frame.waterSurface=sampledWater+terrain.top;
          }
          const level=probe?sampledWater:recoveryWater;
          const more=i+1<steps&&(!data.recovery?canContinueWalk(frame):level!==undefined&&
            (data.recovery==='wet'?probe&&frame.rig[2]<=level:
              canContinueRecovery(frame,data.recovery,level,probe?0:microduckRecoveryWaterClearance)));
          frame.serviceMs=performance.now()-start;frame.motion=data.motion;
          frame.batchMore=more;frame.batchIndex=i;
          publish(frame);
          if(!more)break;
        }finally{job?.finish();}
      }
    }else{
      if(data.obstacles){obstacles=data.obstacles;session.setObstacles(equipment?equipment.obstacles(obstacles):obstacles);}
      const frame=session.frame();
      equipment?.place(frame);
      if(data.terrain)terrain=terrainFor(data.terrain,frame);
      publish(frame);
    }
    if(data.warmAlternate){
      const alternate=!rollers;
      setTimeout(()=>preloadMicroduck(alternate,positionServo).catch(error=>console.warn('MicroDuck alternate runtime:',error)),750);
    }
  }catch(error){
    if(data.parentPort||data.detachParent){self.postMessage({taxiHandoff:'failed',taxiId:data.taxiId,error:error.message});return;}
    self.postMessage({error:error.message,recoverable:!!session&&switchPlant});
  }
}

let queue=Promise.resolve();
self.onmessage=({data})=>{queue=queue.then(()=>handle(data));};
