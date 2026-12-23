// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Defender110;
model Plant "Defender 110 P300 S with four wheel terrain-height inputs"
  input Real previous[21] "East, north, heading, signed speed, steer, travel, heave, heave rate, gear, shift time, engine RPM, pitch, pitch rate, roll, roll rate, throttle, brake, four wheel travels";
  input Real ground[4](each unit="m") "Terrain heights at front left, front right, rear left and rear right";
  input Real drive, brake, steering, boost;
  input Real reverseRequest=0;
  input Real dt(unit="s",min=0);
  input Real roof[3](each unit="m") "Right, forward and up from the vehicle body origin";
  input Real obstacles[:,7]=zeros(0,7) "Static solid boxes in the world, Collision box rows";
  input Real bodies[:,8]=zeros(0,8) "Other vehicles' body rows, each a Collision box row then that vehicle's id; a row of zero extent is no body";
  parameter Real bodyId=0 "This vehicle's id, which no other vehicle has";
  output Real state[21], wheelsENU[4,3], wheelSpin[4], wheelSteer[2];
  output Real chassisENU[3], attitude[3], cameraENU[3];
  output Real engineRPM, gear, braking;
  output Real tireSlipRatio[4] "Longitudinal slip in wheel order, positive for forward wheel overspeed";
  output Real tireSlipAngle[4](each unit="rad") "Lateral tire slip angle in wheel order";
  output Real tireSkidDemand(min=0,max=1) "Peak normalized scrub demand on the loaded tread";
  output Real tireSlipSpeed(unit="m/s") "Largest estimated tread slip speed among loaded wheels";
  output Real bumpStopClearance[4](each unit="m") "Remaining compression before the mechanical limit";
  output Real suspensionENU[4,3], wheelNormal[4], driveBrakeENU[2,3];
  output Real groundSites[4,3](each unit="m")
    "Wheel centers at rest in the previous sample's pose: where the ground input is read";
  output Real body[8] "The body as a Collision box row, where it was at the start of this step, then its id";

  final parameter Real wheelbase(unit="m")=3.0226;
  final parameter Real halfTrack(unit="m")=.853;
  final parameter Real wheelRadius(unit="m")=.407 "Visual and rigid terrain-contact radius";
  final parameter Real bodyHalfLength(unit="m")=4.758/2 "Body length without the spare wheel, centred between the axles";
  final parameter Real bodyHalfWidth(unit="m")=1.996/2 "Body width with the mirrors folded";
  final parameter Real bodyHalfHeight(unit="m")=1 "Approximate vertical extent of the upright vehicle";
protected
  constant Real pi=3.141592653589793;
  constant Real gravity(unit="m/s2")=9.80665;
  constant Real finalDrive=4.10;
  constant Real tireRollingRadius(unit="m")=.398;
  constant Real gearRatios[8]={4.71,3.14,2.11,1.67,1.28,1,.84,.67};
  constant Real governedSpeed(unit="m/s")=119*.44704;
  constant Real reverseRatio=3.30 "Approximate reverse reduction";
  constant Real reverseLimit(unit="m/s")=5 "Park reversing limit";
  constant Real curbMass(unit="kg")=2284;
  constant Real drivelineEfficiency=.85;
  constant Real rotatingWheelMass(unit="kg")=68 "Equivalent longitudinal mass of tires and axles";
  constant Real inputInertia(unit="kg.m2")=.10 "Estimated engine and locked converter inertia";
  constant Real sprungMass(unit="kg")=2052;
  constant Real pitchInertia(unit="kg.m2")=3500;
  constant Real rollInertia(unit="kg.m2")=1150;
  constant Real wheelRate[4](each unit="N/m")={62000,62000,65000,65000};
  constant Real damperRate[4](each unit="N.s/m")={6150,6150,6450,6450};
  constant Real antiRollRate(unit="N.m/rad")=55000;
  // The CAD wheel wells clear the swept tires over this road-height travel range.
  constant Real jounceLimit(unit="m")=.060;
  constant Real reboundLimit(unit="m")=.135;
  constant Real bumpEngagement(unit="m")=.042;
  constant Real bumpRate(unit="N/m")=220000;
  constant Real shiftDuration(unit="s")=.26;
  constant Real roadFriction=.97;
  constant Real peakTireSlip[2]={.12,.15} "Dry-road calibration of slip ratio and tangent of slip angle at peak force";
  constant Real idleRPM=850;
  constant Real launchRPM=2150;
  final parameter Real along[4]={wheelbase/2,wheelbase/2,-wheelbase/2,-wheelbase/2};
  final parameter Real side[4]={-halfTrack,halfTrack,-halfTrack,halfTrack};
  Real throttle, brakeLevel, speed, yaw, midYaw, curvature, turnRate;
  Real maxSteer, coupledRPM[8], currentRPM, converterRPM, slip, torqueGain, previousRPM;
  Real roadPitch, roadRoll, roadForce, torque, shiftPhase, shiftTorque, governor;

  Real driveForce, brakeForce, acceleration, traction, wheelForces[4], wheelTravel[4];
  Real previousWheelHeight[4], previousVerticalScale, supportedTravel[4], wheelVerticalRate[4];
  Real driveRatio, effectiveMass;
  Real wheelRest[4,3], wheelOffset[4,3], jounce[4], heightFloor[4];
  Real freeEast(unit="m"), freeNorth(unit="m") "Body position before any solid acts";
  Real bodyDepth(unit="m") "Plan overlap with the deepest other body";
  Real bodyNormal[2] "Plan push out of that body";
  Real clearEast(unit="m"), clearNorth(unit="m") "Body position after its share of that overlap";
  Real collisionCenterUp(unit="m") "Body box centre above the chassis reference at the floor";
  Real wallDepth(unit="m") "Plan overlap with the deepest static solid";
  Real wallNormal[2] "Plan push out of that solid";
  Real verticalScale, unconstrainedHeight, unconstrainedHeaveRate, pitchMoment, rollMoment;
  Real previousGear, nextGear, direction, previousSpeed, averageSpeed;
  Real steerAtWheel[4], wheelSpeed[4];
  Real tireDemand[2](each unit="N"), tireSlip[4,2];
  Real treadSlipSpeed[4](each unit="m/s"), loadedSlipSpeed[4](each unit="m/s");
  Real driveEnabled;
  constant Real cornerLoad(unit="N")=sprungMass*gravity/4;

  function engineTorque "Crankshaft torque curve through the published peak torque and power"
    input Real rpm;
    output Real torque(unit="N.m");
  protected
    constant Real speeds[6]={850,1500,4500,5500,6200,6500};
    constant Real torques[6]={190,400,400,383.7,312,0};
  algorithm
    torque := torques[1];
    for i in 1:5 loop
      if rpm >= speeds[i] then
        torque := torques[i]+(torques[i+1]-torques[i])*
          min(1,(rpm-speeds[i])/(speeds[i+1]-speeds[i]));
      end if;
    end for;
  end engineTorque;

  function automaticGear
    input Real current;
    input Real shaftRPM[8], currentRPM, throttle, brakeLevel;
    output Real selected;
  protected
    Real upshiftRPM, downshiftRPM;
  algorithm
    upshiftRPM := 1750+4150*throttle;
    downshiftRPM := 1050+2350*throttle;
    selected := current;
    if brakeLevel < .05 and current < 8 and currentRPM > upshiftRPM then
      selected := current+1;
    elseif current > 1 and currentRPM < downshiftRPM then
      // Select the lowest gear under the load-dependent upshift threshold.
      for g in 1:8 loop
        if g < selected and shaftRPM[g] < upshiftRPM*.91 then
          selected := g;
        end if;
      end for;
    end if;
  end automaticGear;
equation
  brakeLevel = previous[17]+(min(1,max(0,brake))-previous[17])*(1-exp(-dt/.055));
  driveEnabled = noEvent(if (previous[9]<0) <> (reverseRequest>.5) then 0 else 1);
  direction = noEvent(if (if abs(previous[4])<=.03 then reverseRequest>.5 else previous[9]<0) then -1 else 1);
  previousSpeed = abs(previous[4]);
  throttle = previous[16]+(min(1,max(0,drive))*driveEnabled*(.70+.30*min(1,max(0,boost)))*
    (1-min(1,max(0,brake)))-previous[16])*(1-exp(-dt/.43));
  previousGear = noEvent(if previous[9]<0 then -1 else max(1,min(8,previous[9])));
  for g in 1:8 loop
    coupledRPM[g] = previousSpeed*gearRatios[g]*finalDrive*60/(2*pi*tireRollingRadius);
  end for;
  previousRPM = sum(noEvent(if abs(g-previousGear)<.5 then coupledRPM[g] else 0) for g in 1:8);
  nextGear = noEvent(if direction<0 then -1 elseif previousSpeed<.35 or previousGear<0 then 1 elseif previous[10]>0 then previousGear
    else automaticGear(previousGear,coupledRPM,previousRPM,throttle,brakeLevel));
  gear = nextGear;
  state[10] = noEvent(if abs(nextGear-previousGear)>.5 then shiftDuration else max(0,previous[10]-dt));
  shiftPhase = 1-state[10]/shiftDuration;
  shiftTorque = 1-.70*sin(pi*shiftPhase);
  currentRPM = noEvent(if direction<0 then previousSpeed*reverseRatio*finalDrive*60/(2*pi*tireRollingRadius)
    else sum(noEvent(if abs(g-nextGear)<.5 then coupledRPM[g] else 0) for g in 1:8));
  converterRPM = max(currentRPM,idleRPM+(launchRPM-idleRPM)*throttle*
    max(0,1-previousSpeed/10));
  slip = 1-currentRPM/max(idleRPM,converterRPM);
  torqueGain = 1+.55*max(0,slip);
  engineRPM = previous[11]+(min(6500,converterRPM)-previous[11])*(1-exp(-dt/.12));
  governor = max(0,min(1,(noEvent(if direction<0 then reverseLimit else governedSpeed)-previousSpeed)/.24));

  roadPitch = atan((ground[1]+ground[2]-ground[3]-ground[4])/(2*wheelbase));
  roadRoll = atan((ground[1]+ground[3]-ground[2]-ground[4])/(4*halfTrack));
  roadForce = .013*curbMass*gravity*min(1,previousSpeed/.45)+
    .5*1.225*1.23*previousSpeed^2+direction*curbMass*gravity*sin(roadPitch);
  traction = roadFriction*curbMass*gravity*cos(roadPitch);
  torque = throttle*engineTorque(engineRPM)*torqueGain*shiftTorque*governor;
  driveRatio = finalDrive*noEvent(if direction<0 then reverseRatio
    else sum(noEvent(if abs(g-nextGear)<.5 then gearRatios[g] else 0) for g in 1:8));
  driveForce = min(traction,torque*driveRatio*drivelineEfficiency/tireRollingRadius)
    *(1-min(1,max(0,brake)))*driveEnabled;
  brakeForce = brakeLevel*traction;
  effectiveMass = curbMass+rotatingWheelMass+inputInertia*(driveRatio/tireRollingRadius)^2*
    max(0,1-slip)*throttle*(1-brakeLevel);
  acceleration = (driveForce-roadForce-brakeForce)/effectiveMass;
  speed = direction*max(0,direction*previous[4]+dt*acceleration);
  braking = brakeLevel;
  // Full parking lock and progressive steering authority as road speed rises.
  maxSteer = min(.62,atan(8.2*wheelbase/max(1,speed^2)));
  state[5] = previous[5]+max(-1.8*dt,min(1.8*dt,maxSteer*min(1,max(-1,steering))-previous[5]));
  curvature = tan(state[5])/wheelbase;
  turnRate = speed*curvature;
  yaw = previous[3]+dt*turnRate;
  midYaw = (yaw+previous[3])/2;
  averageSpeed = (speed+previous[4])/2;
  // Estimate each tire's share of the bicycle model's commanded forces.
  // The body center is midway between the axles, so the static demand is
  // split evenly. Each corner's grip uses its own suspension reaction.
  tireDemand = {direction*(driveForce-brakeForce),curbMass*speed*turnRate}/4;
  // Solids stop the body inelastically: it is moved out along the shallowest separating
  // axis, and a speed that would carry it back in is removed. Against another vehicle it
  // moves out by half the overlap, because that vehicle moves out by the other half in its
  // own step. Static solids act last and in full, so the body never ends a step inside one.
  freeEast = previous[1]+dt*(speed+previous[4])/2*sin(midYaw);
  freeNorth = previous[2]+dt*(speed+previous[4])/2*cos(midYaw);
  collisionCenterUp = previous[7]+bodyHalfHeight;
  (bodyDepth, bodyNormal) = Rumoca.Collision.yawBoxDeepest(
    {freeEast, freeNorth, collisionCenterUp, bodyHalfLength, bodyHalfWidth, bodyHalfHeight, pi/2-yaw},
    bodies[:,1:7], true, bodyId, bodies[:,8], checkHeight=true);
  clearEast = freeEast+bodyDepth/2*bodyNormal[1];
  clearNorth = freeNorth+bodyDepth/2*bodyNormal[2];
  (wallDepth, wallNormal) = Rumoca.Collision.yawBoxDeepest(
    {clearEast, clearNorth, collisionCenterUp, bodyHalfLength, bodyHalfWidth, bodyHalfHeight, pi/2-yaw},
    obstacles, checkHeight=true);
  state[1] = clearEast+wallDepth*wallNormal[1];
  state[2] = clearNorth+wallDepth*wallNormal[2];
  state[3] = yaw;
  state[4] = if noEvent((wallDepth > 0 and speed*(sin(yaw)*wallNormal[1]+cos(yaw)*wallNormal[2]) < 0)
    or (bodyDepth > 0 and speed*(sin(yaw)*bodyNormal[1]+cos(yaw)*bodyNormal[2]) < 0)) then 0 else speed;
  // The row other vehicles receive is this step's starting pose, so two vehicles wired to
  // each other each read a pose that is already known.
  body = {previous[1], previous[2], collisionCenterUp, bodyHalfLength, bodyHalfWidth, bodyHalfHeight, pi/2-previous[3], bodyId};
  state[6] = previous[6]+dt*(speed+previous[4])/2;

  previousVerticalScale = max(.1,cos(previous[12])*cos(previous[14]));
  for k in 1:4 loop
    previousWheelHeight[k] = (wheelRadius*cos(previous[14])-side[k]*sin(previous[14]))*
      cos(previous[12])+along[k]*sin(previous[12]);
    wheelTravel[k] = (ground[k]+wheelRadius-previous[7]-previousWheelHeight[k])/previousVerticalScale;
    supportedTravel[k] = min(jounceLimit,wheelTravel[k]);
    bumpStopClearance[k] = jounceLimit-wheelTravel[k];
    wheelVerticalRate[k] = previous[8]+along[k]*previous[13]-side[k]*previous[15];
    // A hanging wheel cannot transmit a tensile road reaction. The preload
    // balances gravity at nominal ride height, and cancels in the moments.
    wheelForces[k] = noEvent(if wheelTravel[k]<-reboundLimit then 0 else
      max(0,cornerLoad+wheelRate[k]*supportedTravel[k]+bumpRate*max(0,supportedTravel[k]-bumpEngagement)
        -damperRate[k]*wheelVerticalRate[k]));
    wheelRest[k,:] = Rumoca.RigidBody.Ground.bodyOffsetPointENU(zeros(3),attitude,
      {side[k],along[k],wheelRadius});
    // The ground is read under the previous pose, as the rest of the step is
    // computed from it. Reading it under this step's wheels would close a loop
    // through the attitude, which a step in the terrain, such as a curb, can
    // leave without a solution.
    groundSites[k,:] = {previous[1],previous[2],previous[7]}+Rumoca.RigidBody.Ground.bodyOffsetPointENU(
      zeros(3),{previous[3],previous[12],previous[14]},{side[k],along[k],wheelRadius});
    heightFloor[k] = ground[k]+wheelRadius-wheelRest[k,3]-jounceLimit*verticalScale;
    jounce[k] = max(-reboundLimit,min(jounceLimit,
      (ground[k]+wheelRadius-state[7]-wheelRest[k,3])/verticalScale));
    wheelOffset[k,:] = Rumoca.RigidBody.Ground.bodyOffsetPointENU(zeros(3),attitude,{0,0,jounce[k]});
    wheelsENU[k,:] = chassisENU+wheelRest[k,:]+wheelOffset[k,:];
    suspensionENU[k,:] = chassisENU+wheelRest[k,:];
    wheelNormal[k] = wheelForces[k];
    wheelSpeed[k] = (averageSpeed-side[k]*turnRate)*cos(steerAtWheel[k])
      +along[k]*turnRate*sin(steerAtWheel[k]);
    state[k+17] = previous[k+17]+dt*wheelSpeed[k];
    wheelSpin[k] = state[k+17]/wheelRadius;
    tireSlip[k,:] = noEvent(Rumoca.RigidBody.Ground.estimateTireSlip(
      {tireDemand[1]*cos(steerAtWheel[k])+tireDemand[2]*sin(steerAtWheel[k]),
       -tireDemand[1]*sin(steerAtWheel[k])+tireDemand[2]*cos(steerAtWheel[k])},
      roadFriction*wheelNormal[k],peakTireSlip));
    tireSlipRatio[k] = tireSlip[k,1]*min(1,abs(wheelSpeed[k])/3);
    tireSlipAngle[k] = atan(tireSlip[k,2]*min(1,abs(wheelSpeed[k])/3));
    treadSlipSpeed[k] = abs(wheelSpeed[k])*min(1,abs(wheelSpeed[k])/3)*
      sqrt(tireSlip[k,1]^2+tireSlip[k,2]^2);
    loadedSlipSpeed[k] = treadSlipSpeed[k]*min(1,wheelNormal[k]/(.6*cornerLoad));
  end for;
  tireSlipSpeed = max(treadSlipSpeed);
  tireSkidDemand = min(1,max(0,(max(loadedSlipSpeed)-1.15)/1.45));
  verticalScale = max(.1,cos(state[12])*cos(state[14]));
  unconstrainedHeaveRate = previous[8]+dt*(sum(wheelForces)/sprungMass-gravity);
  unconstrainedHeight = previous[7]+dt*unconstrainedHeaveRate;
  state[7] = max(unconstrainedHeight,max(heightFloor));
  state[8] = noEvent(if unconstrainedHeight < max(heightFloor)
    then max(0,unconstrainedHeaveRate) else unconstrainedHeaveRate);
  pitchMoment = wheelbase/2*(wheelForces[1]+wheelForces[2]-wheelForces[3]-wheelForces[4]);
  rollMoment = halfTrack*(wheelForces[1]+wheelForces[3]-wheelForces[2]-wheelForces[4]);
  state[13] = previous[13]+dt*(pitchMoment+
    sprungMass*.42*(speed-previous[4])/max(dt,.001))/pitchInertia;
  state[12] = previous[12]+dt*state[13];
  state[15] = previous[15]+dt*(rollMoment-
    antiRollRate*(previous[14]-roadRoll)-sprungMass*.45*turnRate*speed)/rollInertia;
  state[14] = previous[14]+dt*state[15];
  state[9] = gear;
  state[11] = engineRPM;
  state[16] = throttle;
  state[17] = brakeLevel;
  attitude = {yaw,state[12],state[14]};
  chassisENU = {state[1],state[2],state[7]};
  wheelSteer = {atan(wheelbase*curvature/max(.25,1+halfTrack*curvature)),
    atan(wheelbase*curvature/max(.25,1-halfTrack*curvature))};
  steerAtWheel = {wheelSteer[1],wheelSteer[2],0,0};
  driveBrakeENU[1,:] = direction*driveForce*{sin(yaw),cos(yaw),0};
  driveBrakeENU[2,:] = -direction*brakeForce*{sin(yaw),cos(yaw),0};
  cameraENU = Rumoca.RigidBody.Ground.bodyOffsetPointENU(chassisENU,attitude,roof);
end Plant;
