// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.MantaRay;
model System "Gliding ray with two independently hinged contact surfaces"
  import Contacts=Rumoca.Simulation.Systems.SectionContacts;
  extends Rumoca.Simulation.Robotics.SwimmerSystem(
    final swimmingVelocity=plant.state[4:6],final heading=plant.state[7],
    body=Rumoca.Simulation.Systems.Collision.aggregateBounds({torso.body,port.body,starboard.body},bodyId),
    spawn(positionENU=Plant.homePosition,heading=Modelica.Constants.pi/2-Plant.homeYaw));
  output Real musclePower=plant.musclePower;
  input Real breach(min=0,max=1)=0;
  output Real cadence=plant.activity[1];
  output Real thrust=plant.thrust;
  output Real portWing=plant.wingJoints[1],starboardWing=plant.wingJoints[2];
  extends Rumoca.Marine.Environment.SwimmerDisplacement(
    wakeStations={-1.2,-.75,-.35,0,.35,.75,1.2},wakeRadius={.3,.48,.48,.48,.48,.48,.4},
    wakeHeading=heading,wakePitch=plant.state[8],wakeForward=torso.forward*throughWater,
    wakeLateral=torso.port*throughWater,wakeVolume=sections);
protected
  Real throughWater[3]=swimmingVelocity-water[1,:];
  // Split the disc between the two sides, retaining each wing's own immersion.
  constant Real discShare[6]={.08,.18,.24,.24,.18,.08},wingShare[6]={0,.15,.35,.35,.15,0};
  Real sections[2,6]={{.5*plant.surfaceVolume[1]*discShare[j]+plant.surfaceVolume[i+1]*wingShare[j]
    for j in 1:6} for i in 1:2};
  Plant plant(pilot={1-patrol,turn,pitch,effort,bank},sprint=sprint,
      breach=breach,autoBreach=patrol,
    initialPosition=spawn.positionENU,initialYaw=spawn.yawENU,
    currentVelocity=water[1,:],waterLevel=surface[1],bedHeight=terrain[1],avoidance=avoidance,
    contacts=cat(1,force,moment),contactHinge={axis*port.moment,-axis*starboard.moment});
  Real attitude[3]=plant.state[7:9],rates[3]=plant.state[10:12];
  Contacts torso(final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    final profile=[-4.26,.04,.08,.08;-2.3,.02,.10,.10;-1.2,0,.30,.22;
      -.62,0,.48,.35;0,0,.48,.38;.75,0,.48,.36;1.2,0,.40,.27;1.8,-.17,.61,.11],
    damping=210,origin=sites[1,:],speed=swimmingVelocity,angles=attitude,rates=rates);
  Real axis[3]=torso.frame.rotation[:,1],arm[3]=.48*torso.frame.rotation[:,2];
  Real hingeSpeed[3]=cross(torso.frame.spin,arm);
  Contacts port(final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    final spanwise=true,final profile=wing(1),damping=100,
    origin=sites[1,:]+arm,speed=swimmingVelocity+hingeSpeed,
    angles=attitude+{0,0,plant.wingJoints[1]},rates=rates+{0,0,plant.wingJoints[3]});
  Contacts starboard(final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    final spanwise=true,final profile=wing(-1),damping=100,
    origin=sites[1,:]-arm,speed=swimmingVelocity-hingeSpeed,
    angles=attitude-{0,0,plant.wingJoints[2]},rates=rates-{0,0,plant.wingJoints[4]});
  Real force[3]=torso.force+port.force+starboard.force;
  Real moment[3]=torso.moment+port.moment+starboard.moment+cross(arm,port.force-starboard.force);
  function wing
    input Real side;
    output Real sections[5,4];
  algorithm
    sections:=[side*.19,-.08,1.05,.34;side*.58,-.03,.8,.28;side*1.1,0,.59,.23;
      side*1.65,0,.46,.19;side*2.1,0,.25,.17];
  end wing;
equation
  sites[1,:]=plant.state[1:3];
  rendered.pose.q=torso.orientation;
end System;
