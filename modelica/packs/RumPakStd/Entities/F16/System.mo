within RumPakStd.Entities.F16;
model System "F-16 SI flight model with articulated exterior and world-relative pose"
  import Quat=Rumoca.LieGroups.SO3.Quat;
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1,spawn(heading=0),
    body=Rumoca.Simulation.Systems.Collision.bodyBounds(probePosition,probeRadius,bodyId));
  extends Exterior(
    final positionENU={plant.state[11],plant.state[10],plant.state[12]-altitudeDatum},
    final orientationENU=Quat.product({0,sqrt(0.5),sqrt(0.5),0},
      Quat.product(plant.orientationNED,{0,1,0,0})),
    final aileronDeflection=plant.state[14],
    final elevatorDeflection=plant.state[15],
    final rudderDeflection=plant.state[16],
    final incidence=plant.state[2],
    final verticalSpeed=-plant.velocityNED[3],
    final lighterMainLoad=min(wheelLoads[2],wheelLoads[3]),
    final trueAirspeed=plant.state[1],
    final altitudeMSL=plant.state[12],
    final bank=plant.state[4],
    final pitch=plant.state[5],
    final trueHeading=plant.state[6],
    final spoolStart=if parked then 0 else 0.58,
    final engineLit=engineAvailable,
    final enginePower=plant.state[13]*engineAvailable,
    final noseWheelSteer=wheelSteer,
    final strutCompression=wheelCompression);

  parameter Real altitudeDatum(unit="m")=world.altitudeDatum "Absolute altitude corresponding to the world's ENU up coordinate zero";
  parameter Boolean useLandingGear=true "Enable the three-wheel ground contact fidelity";
  parameter Boolean parked=useLandingGear "Use a cold ramp start instead of the airborne trim point";
  parameter Boolean useSurrogate=false "Use reduced flight loads and slower fuel service" annotation(Evaluate=true);
  parameter Real initialState[16]=Dynamics.launchState(
      spawn.positionENU+{0,0,altitudeDatum+(if parked then Rig.parkedHeight else 0)},spawn.heading,
      if parked then 0 else 502*metresPerFoot,if parked then 0 else .03691,
      if parked then 0 else .03691,if parked then 0 else .1385,radiansPerDegree);
  input Real throttle(min=0,max=1)=if parked then 0 else .1385;
  input Real aileronCommand(unit="rad")=0;
  input Real elevatorCommand(unit="rad")=-0.7588*radiansPerDegree;
  input Real rudderCommand(unit="rad")=0;
  input Real steeringCommand(unit="rad")=rudderCommand "Signed pedal deflection before flight-control corrections";
  input Real engineCutoff(min=0,max=1)=if parked then 1 else 0;
  input Real gameLoss[7](each min=0,each max=1)=zeros(7);
  input Real fuelServiceRequest=0;
  output Real mach(unit="1")=plant.state[1]/(metresPerFoot*sqrt(
    1.4*1716.3*(if altitudeFeet>35000 then 390 else 519*(1-0.703e-5*altitudeFeet))));
  input Real grass[3]=zeros(3);
  input Real brakeCommand(min=0,max=1)=if parked then 1 else 0;

  output Real heightAboveTerrain(unit="m")=positionENU[3]-groundQuery.height[1];
  output Real wheelLoads[3](each unit="N");
  output Real wheelLoad(unit="N") "Combined landing gear normal force";
  output Real damage;
  output Real surfaceDamage[5];
  output Real crashTime(unit="s");
  output Real mainWheelLoad(unit="N");
  output Real wheelSteer(unit="rad");
  output Real wheelCompression[3](each unit="m");
  output Real wheelIntegrity[3];
  output Real wingImpactEnergy[2](each unit="J");
  output Real probePosition[Rig.airframeProbeCount,3];
  output Real probeRadius[Rig.airframeProbeCount];
  output Real wheelContactPosition[3,3];
  output Real groundSpeed(unit="m/s")=sqrt(plant.velocityNED[1]^2+plant.velocityNED[2]^2);
  output Real velocityBody[3](each unit="m/s")=plant.velocityBody;
  output Real bodyRates[3](each unit="rad/s")=plant.bodyRates;
  output Real grossMass(unit="kg")=plant.mass;
  output Real fuelRemaining(unit="kg")=fuel.remaining;
  output Real fuelFlow(unit="kg/s")=fuel.burnRate;
  output Real fuelAvailable(unit="1")=fuel.available;
protected
  Rumoca.Simulation.Systems.Collision.TerrainQuery groundQuery(
    final nSites=4+Rig.airframeProbeCount,
    sites=cat(1,{positionENU},wheelContactPosition,probePosition));
  FuelSystem fuel(final servicePeriod=if useSurrogate then 0.2 else 0.1,
    leak=gameLoss[7],serviceRequest=fuelServiceRequest,
    parked=if crashTime<0 and brakeCommand>0.5 and mainWheelLoad>500 and plant.state[1]<0.5 then 1 else 0,
    enable=if crashTime>=0 or engineCutoff>0.5 or gameLoss[6]>=1 or gameLoss[7]>=1 then 0 else 1,
    power=plant.state[13],altitude=plant.state[12],mach=mach);
  F16 plant(final initialState=initialState,final useSurrogate=useSurrogate,
    massOffset=fuel.remaining-0.5*fuel.capacity,
    gearLoad=contactWrench,surfaceDamage=surfaceDamage,
    speedBrakeDeflection=speedBrakeAngle,
    gearDeployment=if useLandingGear then gearExtension else 0,
    flapDeployment=if useLandingGear then sum(flaperonAngles)/(40*radiansPerDegree) else 0,
    throttle=engineAvailable*throttle,propulsionFraction=engineAvailable,aileronCommand=aileronCommand,
    elevatorCommand=elevatorCommand,rudderCommand=rudderCommand);
  Real contactWrench[6];
  Real altitudeFeet=plant.state[12]/metresPerFoot;
  Real engineAvailable=fuel.available*(1-gameLoss[6]);
  LandingGear gear(position=positionENU,orientation=orientationENU,velocity=plant.velocityBody,
    spin=plant.state[7:9],extension=gearExtension,steer=steeringCommand,brake=brakeCommand,grass=grass) if useLandingGear;
  AirframeContact airframeContacts(final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    surfaceLoss=gameLoss[1:5],position=positionENU,orientation=orientationENU,
    velocity=plant.velocityBody,spin=plant.state[7:9]) if useLandingGear;
equation
  sites[1,:]=positionENU;
  if useLandingGear then
    gear.surface=groundQuery.height[2:4];
    airframeContacts.terrain=groundQuery.height[5:4+Rig.airframeProbeCount];
    contactWrench=gear.wrench+airframeContacts.wrench;
    wheelLoads=gear.normalForce;
    wheelLoad=sum(gear.normalForce);
    mainWheelLoad=gear.normalForce[2]+gear.normalForce[3];
    wheelSteer=gear.noseSteer;
    wheelCompression=gear.compression;
    wheelIntegrity=gear.integrity;
    wingImpactEnergy=airframeContacts.wingEnergy;
    probePosition=airframeContacts.probePosition;
    probeRadius=airframeContacts.probeRadius;
    wheelContactPosition=gear.wheelCentre;
    damage=max(airframeContacts.damage,max(gameLoss));
    surfaceDamage=airframeContacts.surfaceDamage;
    crashTime=airframeContacts.crashTime;
  else
    contactWrench=zeros(6);
    wheelLoads=zeros(3);
    wheelLoad=0;
    mainWheelLoad=0;
    wheelSteer=0;
    wheelCompression=zeros(3);
    wheelIntegrity=ones(3);
    wingImpactEnergy=zeros(2);
    probePosition=zeros(Rig.airframeProbeCount,3);
    probeRadius=zeros(Rig.airframeProbeCount);
    wheelContactPosition=zeros(3,3);
    damage=max(gameLoss);
    surfaceDamage=gameLoss[1:5];
    crashTime=-1;
  end if;
  annotation(Documentation(info="<html><p>The flight plant uses a MultiBodyLie free body with Stevens–Lewis loads. The runway fidelity integrates Cartesian velocity and adds gear contact forces and moments from the world terrain. The exterior uses the simulated actuator states. Extension and damage apply approximate aerodynamic increments in the runway model.</p></html>"));
end System;
