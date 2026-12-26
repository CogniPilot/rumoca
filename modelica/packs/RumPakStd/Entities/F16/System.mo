within RumPakStd.Entities.F16;
model System "F-16 SI flight model with articulated exterior and world-relative pose"
  import Quat=Rumoca.LieGroups.SO3.Quat;
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1,spawn(heading=0));
  extends Exterior(
    final positionENU={plant.state[11],plant.state[10],plant.state[12]-altitudeDatum},
    final orientationENU=Quat.product({0,sqrt(0.5),sqrt(0.5),0},
      Quat.product(plant.orientationNED,{0,1,0,0})),
    final aileronDeflection=plant.state[14],
    final elevatorDeflection=plant.state[15],
    final rudderDeflection=plant.state[16],
    final incidence=plant.state[2],
    final lighterMainLoad=min(wheelLoads[2],wheelLoads[3]),
    final trueAirspeed=plant.state[1],
    final altitudeMSL=plant.state[12],
    final bank=plant.state[4],
    final pitch=plant.state[5],
    final trueHeading=plant.state[6],
    final enginePower=plant.state[13]*engineAvailable,
    final noseWheelSteer=wheelSteer,
    final strutCompression=wheelCompression);

  parameter Real altitudeDatum(unit="m")=world.altitudeDatum "Absolute altitude corresponding to the world's ENU up coordinate zero";
  parameter Boolean useLandingGear=true "Enable the three-wheel ground contact fidelity";
  parameter Boolean useTerrainBatch=false annotation(Evaluate=true);
  input Real terrainSamples[4+Rig.airframeProbeCount](each unit="m")=zeros(4+Rig.airframeProbeCount)
    "World terrain heights at the body, wheels, and airframe probes";
  parameter Boolean parked=useLandingGear "Use a cold ramp start instead of the airborne trim point";
  input Real throttle(min=0,max=1)=if parked then 0 else .1385;
  input Real aileronCommand(unit="rad")=0;
  input Real elevatorCommand(unit="rad")=-0.7588*radiansPerDegree;
  input Real rudderCommand(unit="rad")=0;
  input Real steeringCommand(unit="rad")=rudderCommand "Signed pedal deflection before flight-control corrections";
  input Real engineCutoff(min=0,max=1)=if parked then 1 else 0;
  input Real grass[3]=zeros(3);
  input Real brakeCommand(min=0,max=1)=if parked then 1 else 0;
  F16 plant(initialState=Dynamics.launchState(
      spawn.positionENU+{0,0,altitudeDatum+(if parked then Rig.parkedHeight else 0)},spawn.heading,
      if parked then 0 else 502*metresPerFoot,if parked then 0 else .03691,
      if parked then 0 else .03691,if parked then 0 else .1385,radiansPerDegree),
    gearLoad=contactWrench,surfaceDamage=surfaceDamage,
    speedBrakeDeflection=speedBrakeAngle,
    gearDeployment=if useLandingGear then gearExtension else 0,
    flapDeployment=if useLandingGear then sum(flaperonAngles)/(40*radiansPerDegree) else 0,
    throttle=engineAvailable*throttle,propulsionFraction=engineAvailable,aileronCommand=aileronCommand,
    elevatorCommand=elevatorCommand,rudderCommand=rudderCommand);

  output Real heightAboveTerrain(unit="m")=positionENU[3]-(if useTerrainBatch then terrainSamples[1]
    else world.terrain(positionENU,time,worldData));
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
protected
  Real contactWrench[6];
  Real engineAvailable=if crashTime>=0 or engineCutoff>0.5 then 0 else 1;
  LandingGear gear(position=positionENU,orientation=orientationENU,velocity=plant.velocityBody,
    spin=plant.state[7:9],extension=gearExtension,steer=steeringCommand,brake=brakeCommand,grass=grass) if useLandingGear;
  Rumoca.Simulation.Systems.SurfaceContacts worldContacts(
    final nProbes=Rig.airframeProbeCount,final nObstacles=nObstacles,
    position=positionENU,offsets=airframeContacts.probeOffset,radii=airframeContacts.probeRadius,
    enclosure=airframeContacts.boundsRadius,boxes=obstacles) if useLandingGear;
  AirframeContact airframeContacts(position=positionENU,orientation=orientationENU,
    velocity=plant.velocityBody,spin=plant.state[7:9],witnesses=worldContacts.witnesses) if useLandingGear;
equation
  sites[1,:]=positionENU;
  if useLandingGear then
    for i in 1:3 loop
      gear.surface[i]=if useTerrainBatch then terrainSamples[1+i] else world.terrain(gear.wheelCentre[i,:],time,worldData);
    end for;
    for i in 1:airframeContacts.nProbes loop
      worldContacts.terrain[i]=if useTerrainBatch then terrainSamples[4+i]
        else world.terrain(airframeContacts.probePosition[i,:],time,worldData);
    end for;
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
    damage=airframeContacts.damage;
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
    damage=0;
    surfaceDamage=zeros(5);
    crashTime=-1;
  end if;
  annotation(Documentation(info="<html><p>The flight plant uses a MultiBodyLie free body with Stevens–Lewis loads. The runway fidelity integrates Cartesian velocity and adds gear contact forces and moments from the world terrain. The exterior uses the simulated actuator states. Extension and damage apply approximate aerodynamic increments in the runway model.</p></html>"));
end System;
