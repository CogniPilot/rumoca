// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.ScubaDiver;
model System "Diver with independently moving limbs, equipment and foot supports"
  extends Rumoca.Simulation.Robotics.SwimmerSystem(
    final swimmingVelocity=plant.state[4:6],final heading=plant.state[7],
    body=probes.body,
    spawn(positionENU=Plant.homePosition,heading=Modelica.Constants.pi/2-Plant.homeYaw));
  output Real musclePower=plant.mechanicalPower;
  input Real trim(min=0,max=1)=0,vestValve(min=-1,max=1)=0,lamp(min=0,max=1)=0;
  output Real remaining=plant.gauge[1];
  output Real ambient=plant.gauge[2];
  output Real breathingTime=plant.computer[3];
  output Real noStop=plant.computer[2];
  output Real ceiling=plant.gauge[3];
  output Real maxDepth=lastLog[1];
  output Real volume=plant.vestLitres;
  output Real kick=plant.activity[1];
protected
  discrete Real lastLog[5](start={0,60,0,0,0},each fixed=true);
  Plant plant(pilot={1-patrol,turn,pitch,effort,bank},sprint=sprint,
      priorLog=lastLog,vestValve=vestValve,neutralTrim=trim,torchEquipped=lamp,
    initialPosition=spawn.positionENU,initialYaw=spawn.yawENU,
    currentVelocity=water[1,:],waterLevel=surface[1],bedHeight=terrain[1],
    avoidance=avoidance[1:3],support=probes.force,footLoad=probes.normalLoad[4:5]);
  Rumoca.Simulation.Systems.ProbeContacts probes(final nProbes=9,
    final radii={.25,.14,.11,.06,.06,.035,.035,.055,.055},
    final damping={900,220,350,630,630,55,55,80,80},
    position=sites[1,:],centres=plant.probePosition,velocity=plant.probeVelocity,
    final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),bodyId=bodyId);
equation
  when sample(1,1) then
    lastLog=pre(plant.diveLog);
  end when;
  sites[1,:]=plant.state[1:3];
  rendered.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(plant.state[7],plant.state[8],plant.state[9]);
end System;
