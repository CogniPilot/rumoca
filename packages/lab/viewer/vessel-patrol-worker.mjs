import {rdd2Patrol} from './rdd2-patrol.mjs';
import {PatrolOrbit,patrolRoutes} from './generated/scene-projections.mjs';
import {loadInstance} from './fmi3/instance.mjs';
let mission,patrol;
import {beginWorkerJob} from './worker-profile.mjs';
const routes=Object.fromEntries(patrolRoutes.craft.map((name,index)=>[name,patrolRoutes.routes[index]]));

// The rider transfers its live FMI instance at latch and gets the evolved instance back on release.
function takePassenger(port){
  let plant,queue=Promise.resolve();
  port.onmessage=({data})=>{queue=queue.then(async()=>{
    if(data.saved){
      if(plant)throw Error('Taxi already owns a MicroDuck physics instance');
      const {openMicroduck}=await import('./microduck-runtime.mjs');
      const next=await openMicroduck(true,data.rollers,data.positionServo,{spawn:data.spawn,boardwalk:data.boardwalk});
      try{next.restore(data.saved);}catch(error){next.close();throw error;}
      plant=next;
      port.postMessage({ready:true});return;
    }
    if(!plant)throw Error('Taxi is waiting for the MicroDuck physics state');
    if(data.detach){
      const saved=plant.checkpoint();port.postMessage({saved},[saved.plant.bytes.buffer]);return;
    }
    if(data.release){
      plant.close();plant=undefined;port.postMessage({released:true});port.close();
      self.postMessage({passengerDetached:true});return;
    }
    const job=beginWorkerJob('Advance attached MicroDuck',20);
    try{
      if(data.environment)plant.setEnvironment(data.environment);
      if(data.obstacles)plant.setObstacles(data.obstacles);
      if(data.tof)plant.setTof(data.tof);
      const frame=await plant.advance(data.twist,data.pads,data.motion,job);
      port.postMessage({frame},[frame.rig.buffer]);
      job?.phase('Pose readback', 'io');
    }finally{job?.finish();}
  }).catch(e=>port.postMessage({error:e.message}));};
}
self.onmessage=async ({data})=>{
  if(data.passengerPort){takePassenger(data.passengerPort);return;}
  const {row,index:i,time,budgetMs,flight,traffic,upwind,resume}=data;
  const job=beginWorkerJob('Advance patrol',budgetMs);
  try{
    if(row.kind==='drone'){
      mission??=rdd2Patrol(flight.home,row.patrolPose,time,flight.resume,await loadInstance('Rdd2TaxiRope',{}));
      const state=mission(time,flight);job?.phase('Flight guidance','control');
      self.postMessage(state);job?.phase('Publish pose','io');return;
    }
    const [centerEast,centerNorth,a,b,speed,orbit,cruiseHeight,surface,powered]=routes[row.kind];
    const [launchEast,launchNorth,launchHeight,launchYaw]=row.patrolPose??[0,0,0,0];
    const {angle,east,north,up:height,heading,rate,targetEast,targetNorth}=PatrolOrbit({
      centerEast,centerNorth,a,b,speed,height:cruiseHeight,surface,slot:row.patrolSlot??i,phase:row.phase??0,
      offset:row.patrol??0,assigned:+(row.patrol!==undefined),stamp:time,started:row.started,
      placed:+!!row.patrolPose,launchEast,launchNorth,launchHeight,launchYaw});
    if(surface){
      const [,previousEast,previousNorth,previousHeading,previousSpeed]=resume??[angle,east,north,heading,speed];
      const target=[targetEast,targetNorth];
      if(!patrol){
        const model=await loadInstance('PatrolNavigation',{
          initialEast:previousEast,initialNorth:previousNorth,initialHeading:previousHeading,
          initialSpeed:previousSpeed,powered,target,traffic,upwind,cruiseSpeed:speed});
        patrol={model,started:time};
      }
      const {model,started}=patrol;
      model.set('target',target);model.set('traffic',traffic);
      model.set('upwind',upwind);model.set('cruiseSpeed',speed);
      while(model.time+patrolRoutes.helmPeriod-1e-6<time-started)model.advance(patrolRoutes.helmPeriod);
      const state=model.getMany(['east','north','heading','speed','ve','vn','yawRate']);
      job?.phase('Patrol guidance','control');
      self.postMessage({surface:[angle,...state.slice(0,4),orbit,...state.slice(4)]});
      job?.phase('Publish pose','io');
      return;
    }
    job?.phase('Patrol guidance','control');
    self.postMessage({angle,east,north,height,heading,speed,orbit,a,b,rate});
    job?.phase('Publish pose','io');
  }finally{job?.finish();}
};
