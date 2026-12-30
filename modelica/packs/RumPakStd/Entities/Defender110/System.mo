within RumPakStd.Entities.Defender110;
model System "World-coupled Defender110 with driver commands"
  extends Rumoca.Simulation.Robotics.PartialSystem(spawn(heading=0),final nSites=4,body=plant.body);
  output Real terrain[nSites]=groundQuery.height "Terrain height at each site [m]";
  extends Rumoca.Simulation.Robotics.Body(rendered(maxLinks=6));
  parameter Real stepTime(unit="s",min=Modelica.Constants.small)=.02;
  parameter Real initialState[21]=cat(1,{spawn.positionENU[1],spawn.positionENU[2],spawn.heading},zeros(3),
    {spawn.positionENU[3]},zeros(14));
  parameter Real drivePowerLimit(min=0,max=1)=1 "Maximum accelerator command as a fraction of the full range";
  input Real drive=0 "Accelerator pedal, 0 to 1";
  input Real brake=0 "Brake pedal, 0 to 1";
  input Real steering=0 "Steering wheel, -1 full left to 1 full right";
  input Real boost=0 "Share of the remaining engine torque, 0 to 1";
  input Real reverseRequest=0 "Above 0.5 selects reverse once the vehicle has stopped";
  output Real tireSqueal(min=0,max=1,start=0,fixed=true) "Sustained tire scrub fades in and out";
  output Real engineStarts(start=0,fixed=true) "Engine start event count";
  output Real suspensionBottomOuts(start=0,fixed=true) "Suspension impact event count";
  output Real chassisENU[3](each unit="m")=plant.chassisENU "Body origin";
  output Real attitude[3](each unit="rad")=plant.attitude "Heading clockwise from north, pitch and roll";
  output Real wheelsENU[4,3](each unit="m")=plant.wheelsENU "Front left, front right, rear left and rear right wheel centers";
  output Real wheelSpin[4](each unit="rad")=plant.wheelSpin;
  output Real wheelSteer[2](each unit="rad")=plant.wheelSteer "Front left and front right";
  output Real speed(unit="m/s")=plant.state[4] "Negative in reverse";
  output Real engineRPM=plant.engineRPM;
  output Real gear=plant.gear "-1 in reverse";
  output Real braking=plant.braking;
  output Real tireSlipRatio[4]=plant.tireSlipRatio "Longitudinal slip in wheel order";
  output Real tireSlipAngle[4](each unit="rad")=plant.tireSlipAngle "Lateral slip in wheel order";
  output Real tireSlipSpeed(unit="m/s")=plant.tireSlipSpeed "Largest estimated tread slip speed";
  output Real wheelNormal[4](each unit="N")=plant.wheelNormal "Vertical contact loads in wheel order";
protected
  Rumoca.Simulation.Systems.Collision.TerrainQuery groundQuery(final nSites=nSites,sites=sites);
  discrete Real held[21](start=initialState,each fixed=true);
  discrete Boolean atBumpStop[4](each start=false,each fixed=true);
  discrete Real impactCooldown(unit="s",start=0,fixed=true);
  constant Real squealDelay(unit="s")=.2;
  discrete Real skidTime(unit="s",start=0,fixed=true);
  discrete Real squealTarget(start=0,fixed=true);
  discrete Boolean newImpact(start=false,fixed=true);
  Real instrumentReading[2]={abs(plant.state[4]),plant.engineRPM} "Speed and engine rpm";
  Real needleAngle[2](each unit="rad");
  Real steeringAngles[4]={plant.wheelSteer[1],plant.wheelSteer[2],0,0} "Steer angle of each wheel; the rear wheels don't steer";
  Plant plant(previous=held,ground=terrain,dt=stepTime,roof=zeros(3),drive=drive*min(1,max(0,drivePowerLimit)),brake=brake,
    steering=steering,boost=boost,reverseRequest=reverseRequest,obstacles=obstacles,bodies=bodies,bodyId=bodyId);
equation
  when sample(stepTime,stepTime) then
    held=pre(plant.state);
    skidTime=if pre(plant.tireSkidDemand)>0 then min(squealDelay,pre(skidTime)+stepTime) else 0;
    squealTarget=if skidTime>=squealDelay then pre(plant.tireSkidDemand) else 0;
    tireSqueal=pre(tireSqueal)+min(stepTime/.25,max(-stepTime/.18,squealTarget-pre(tireSqueal)));
    atBumpStop={pre(plant.bumpStopClearance[k])<=0 for k in 1:4};
    newImpact=sum(if atBumpStop[k] and not pre(atBumpStop[k]) then 1 else 0 for k in 1:4)>0;
    engineStarts=pre(engineStarts)+(if pre(held[11])<500 and pre(plant.engineRPM)>=500 then 1 else 0);
    suspensionBottomOuts=pre(suspensionBottomOuts)+(if newImpact and pre(impactCooldown)<=0 then 1 else 0);
    impactCooldown=if pre(suspensionBottomOuts)<suspensionBottomOuts then .22
      else max(0,pre(impactCooldown)-stepTime);
  end when;
  sites=plant.groundSites;
  // The Rendered pose: the chassis origin, and the rotation of the body's forward,
  // left and up axes into ENU, taken from the plant's own body-to-ENU transform.
  rendered.pose.r=plant.chassisENU;
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(transpose({
    Rumoca.RigidBody.Ground.bodyOffsetPointENU(zeros(3),plant.attitude,{0,1,0}),
    Rumoca.RigidBody.Ground.bodyOffsetPointENU(zeros(3),plant.attitude,{-1,0,0}),
    Rumoca.RigidBody.Ground.bodyOffsetPointENU(zeros(3),plant.attitude,{0,0,1})}));
  // The four wheels are link rows, in the plant's wheel order: the wheel centre, and
  // the chassis attitude turned by the steer angle about up (front wheels only) and
  // then by the rolled angle about the axle, which is the body's left axis.
  // The plant's steer angle is clockwise, so it is negative about body up.
  rendered.nLinks=6;
  for k in 1:4 loop
    rendered.linkPose[k,:]=cat(1,plant.wheelsENU[k,:],Rumoca.LieGroups.SO3.Quat.product(
      Rumoca.LieGroups.SO3.Quat.product(rendered.pose.q,
        {cos(0.5*steeringAngles[k]),0,0,-sin(0.5*steeringAngles[k])}),
      {cos(0.5*plant.wheelSpin[k]),0,sin(0.5*plant.wheelSpin[k]),0}));
  end for;
  for k in 1:2 loop
    needleAngle[k]=InstrumentGeometry.sweep*(2*min(1,max(0,instrumentReading[k]/InstrumentGeometry.ranges[k]))-1);
    rendered.linkPose[k+4,:]=cat(1,
      Rumoca.RigidBody.Ground.bodyOffsetPointENU(plant.chassisENU,plant.attitude,InstrumentGeometry.centers[k,:]),
      Rumoca.LieGroups.SO3.Quat.product(rendered.pose.q,
        {cos(0.5*needleAngle[k]),sin(0.5*needleAngle[k]),0,0}));
  end for;
  annotation(Documentation(info="<html><p>The four sites are the wheel centers at rest in the previous sample's pose, and the world's terrain elevation at each one is the road height under that wheel for the next step. The driver commands default to a parked vehicle. Bind them where the system is instantiated, or use Drive to set them as the inputs of a simulation.</p></html>"));
end System;
