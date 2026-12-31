// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.HerringGull;
model System "Flapping bird interacting with terrain, supports and other entities"
  import Math=Rumoca.MultiBodyLie.Math;
  extends Rumoca.Simulation.Robotics.WindWaterSystem(final nSites=1,body=skin.body,
    spawn(positionENU=Plant.homePosition,heading=Modelica.Constants.pi/2-Plant.homeYaw));
  input Real pilot[4]=zeros(4) "Manual enable, climb, left bank and effort";
  input Real glideOnly(min=0,max=1)=0;
  output Real height=plant.x[3]-surface[1];
  output Real surfaceSpeed=plant.surfaceMotion[2];
  output Real climbRate=plant.x[6];
  output Real power=plant.power;
  output Real roll=plant.memory[1];
  output Real immersion=plant.surfaceMotion[1];
  output Real portShoulder(unit="rad")=plant.joints[1];
  output Real portWrist(unit="rad")=plant.joints[2];
  output Real starboardShoulder(unit="rad")=plant.joints[3];
  output Real starboardWrist(unit="rad")=plant.joints[4];
  output Real shoulderSweep(unit="rad")=plant.shoulderSweep;
  output Real wristSweep(unit="rad")=plant.wristSweep;
  output Real incidence(unit="rad")=plant.memory[5];
  output Real tailPitch(unit="rad")=plant.tailState[1];
  output Real tailCant(unit="rad")=plant.tailState[2];
  output Real tailSpread(unit="rad")=plant.tailState[5]-.30;
  // The neck lifts as the wings furl on the water. Stabilise the gaze against bank and pitch.
  output Real neckLift(unit="rad")=.58*plant.shoulderSweep;
  output Real headPitch(unit="rad")=-neckLift+.248*plant.shoulderSweep-.81*plant.memory[3];
  output Real headRoll(unit="rad")=.74*roll;
  output Real toeTuck(unit="rad")=1.22*(1-plant.paddlePose);
  output Real portFold(unit="rad")=Visual.halfFan-asin(sin(Visual.halfFan)*plant.webSpread[1]);
  output Real starboardFold(unit="rad")=Visual.halfFan-asin(sin(Visual.halfFan)*plant.webSpread[2]);
  output Real portHip(unit="rad")=plant.joints[5];
  output Real starboardHip(unit="rad")=plant.joints[6];
  output Real portAnkle(unit="rad")=plant.paddleState[2];
  output Real starboardAnkle(unit="rad")=plant.paddleState[3];
protected
  Plant plant(initialPosition=spawn.positionENU,initialYaw=spawn.yawENU,
    wind=air[1,1:2],waterCurrent=water[1,1:2],seaLevel=surface[1],offset=0,glideOnly=glideOnly,pilot=pilot,
    support=cat(1,force,transpose(R)*moment),wingSupport=hingeLoad);
  Rumoca.Simulation.Systems.ProbeContacts skin(final nProbes=9,bodyId=bodyId,
    final radii={.09,.054,.045,.024,.024,.036,.026,.036,.026},
    final damping={28,5,4,9,9,1.2,.7,1.2,.7},
    final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    position=sites[1,:],centres=positions,velocity=velocities);
  Real R[3,3]=Rumoca.LieGroups.SO3.Quat.to_DCM(rendered.pose.q);
  Real forward[3]={cos(plant.x[4]),sin(plant.x[4]),0};
  Real port[3]={-forward[2],forward[1],0};
  Real speed[3]=plant.x[5]*forward+plant.lateralSpeed*port+{0,0,plant.x[6]};
  Real spin[3]={0,0,plant.yawRate}-plant.memory[4]*port-plant.memory[2]*R[:,1];
  Real positions[9,3],velocities[9,3],arms[9,3],motion[9,3];
  Real force[3]={sum(skin.force[:,i]) for i in 1:3};
  Real moments[9,3]={cross(arms[i,:],skin.force[i,:]) for i in 1:9};
  Real moment[3]={sum(moments[:,i]) for i in 1:3};
  Real shoulder[2,3],wrist[2,3],upper[2,3],tip[2,3],hingeLoad[4];
  constant Real fixedSites[5,3]=[0,0,0;.19,0,.04;-.18,0,.02;-.096,.042,-.102;-.096,-.042,-.102];
  constant Real signPort[2]={1,-1};
equation
  sites[1,:]=plant.x[1:3];
  rendered.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(plant.x[4],plant.memory[3],-plant.memory[1]);
  for i in 1:5 loop
    arms[i,:]=R*fixedSites[i,:];
    motion[i,:]=zeros(3);
  end for;
  for k in 1:2 loop
    shoulder[k,:]=R*{.009,signPort[k]*.038,.029};
    upper[k,:]=R*Math.axisRotation({signPort[k],0,0},plant.joints[2*k-1])*{0,signPort[k]*.303,.033};
    wrist[k,:]=shoulder[k,:]+upper[k,:];
    tip[k,:]=R*Math.axisRotation({signPort[k],0,0},plant.joints[2*k-1]+plant.joints[2*k])*
      {-.05,signPort[k]*(plant.span/2-.341),0};
    arms[2*k+4,:]=wrist[k,:];
    arms[2*k+5,:]=wrist[k,:]+tip[k,:];
    motion[2*k+4,:]=signPort[k]*plant.joints[2*k+5]*cross(R[:,1],upper[k,:]);
    motion[2*k+5,:]=motion[2*k+4,:]+signPort[k]*(plant.joints[2*k+5]+plant.joints[2*k+6])*cross(R[:,1],tip[k,:]);
    hingeLoad[2*k]=signPort[k]*(R[:,1]*cross(tip[k,:],skin.force[2*k+5,:]));
    hingeLoad[2*k-1]=hingeLoad[2*k]+signPort[k]*(R[:,1]*cross(upper[k,:],skin.force[2*k+4,:]+skin.force[2*k+5,:]));
  end for;
  for i in 1:9 loop
    positions[i,:]=sites[1,:]+arms[i,:];
    velocities[i,:]=speed+cross(spin,arms[i,:])+motion[i,:];
  end for;
end System;
