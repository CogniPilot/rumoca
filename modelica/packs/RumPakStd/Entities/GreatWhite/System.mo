within RumPakStd.Entities.GreatWhite;
model System "Great white with a moving snout, trunk and caudal contact shell"
  import Contacts=Rumoca.Simulation.Systems.SectionContacts;
  extends Rumoca.Simulation.Robotics.WaterSystem(final nSites=1,
    body=Rumoca.Simulation.Systems.Collision.aggregateBounds({torso.body,snout.body,tail.body},bodyId),
    spawn(positionENU={0,0,-2}));
  parameter Real initialPosition[3](each unit="m")=spawn.positionENU;
  final parameter Real scale=plant.length/4.8;
  extends Rumoca.Simulation.Robotics.SwimmingCommands;
  input Real drive=0;
  output Real swimmingVelocity[3]=speed,musclePower=max(0,plant.shaftPower);
  input Real burst(min=0,max=1)=0;
  output Real cadence=plant.frequency;
  output Real thrust=plant.tailThrust;
  output Real forebodyYaw=plant.forebody[1],trunkFlex=plant.trunkFlex;
  output Real peduncle=plant.x[6]-trunkFlex,caudal=plant.x[8]-plant.x[6],finAngle=plant.finAngle;
  extends Rumoca.Marine.Environment.SwimmerDisplacement(
    wakeStations=plant.buoyArm,wakeRadius=plant.sliceRadius,wakeHeading=yaw,wakePitch=plant.x[3],
    wakeForward=plant.u,wakeLateral=plant.v,wakeVolume={.5*stripVolume,.5*stripVolume});
protected
  // Each interior buoyancy sample straddles two strips. Keep the full end volumes.
  Real stripVolume[6]={(if i==1 then 1 else .5)*plant.surfaceVolume[i]+
    (if i==6 then 1 else .5)*plant.surfaceVolume[i+1] for i in 1:6};
  Real depth=max(0,surface[1]-sites[1,3]);
  Real position[3](start=initialPosition,each fixed=true),yaw(start=spawn.yawENU,fixed=true);
  Plant plant(east=position[1],north=position[2],z=position[3],heading=yaw,surface=surface[1],
    current=water[1,1:2],boatLoad=zeros(3),desiredSpeed=if patrol>.5 then 1.8 else max(0,1+3*effort),
      desiredHeading=yaw+(if patrol>.5 then .35*sin(time*.09) else turn),
      desiredPitch=if patrol>.5 then min(.45,max(-.45,.25*(depth-2))) else .8*pitch,
      drive=drive,bankCommand=.8*bank-.4*turn,sprint=sprint,burst=burst,breachRecruitment=0,ground=loads);
  Real speed[3]={plant.velocity[1],plant.velocity[2],plant.x[2]};
  Real attitude[3]={yaw,plant.x[3],plant.bank[1]},rates[3]={plant.x[9],plant.x[4],plant.bank[2]};
  Contacts torso(final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    final profile=scale*[-1,0,.19,.23;-.46,0,.31,.36;.15,0,.37,.45;.64,0,.38,.43;1.18,0,.33,.35],
    damping=515,origin=position,speed=speed,angles=attitude,rates=rates);
  Real bow[3]=1.25*scale*torso.frame.rotation[:,1];
  Real stern[3]=plant.pivots[3,1]*scale*torso.frame.rotation[:,1];
  Contacts snout(final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    final profile=scale*[.22,0,.28,.28;.62,0,.20,.18;.99,0,.08,.06],damping=330,
    origin=position+bow,speed=speed+cross(torso.frame.spin,bow),
    angles=attitude+{plant.forebody[1],0,0},rates=rates+{plant.forebody[2],0,0});
  Contacts tail(final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    final profile=scale*[-.35,0,.12,.15;-.8,0,.08,.10;-1.14,.09,.05,.54],damping=160,
    origin=position+stern,speed=speed+cross(torso.frame.spin,stern),
    angles=attitude+{plant.x[6],0,0},rates=rates+{plant.x[7],0,0});
  Real force[3]=torso.force+snout.force+tail.force;
  Real moment[3]=torso.moment+snout.moment+tail.moment+cross(bow,snout.force)+cross(stern,tail.force);
  Real loads[9]={torso.forward*force,torso.port*force,force[3],-torso.port*moment,moment[3],
    tail.moment[3],min(torso.terrainGap,min(snout.terrainGap,tail.terrainGap)),
    torso.frame.rotation[:,1]*torso.moment+snout.frame.rotation[:,1]*snout.moment+
    tail.frame.rotation[:,1]*tail.moment,snout.moment[3]};
equation
  sites[1,:]=position;
  der(position)=speed;
  der(yaw)=plant.x[9];
  rendered.pose.q=torso.orientation;
end System;
