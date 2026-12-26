within RumPakStd.Entities.F16;
model Flight "Piloted F-16 in an Earth world"
  extends Rumoca.Simulation.Robotics.Placement;
  replaceable model Environment=Rumoca.Simulation.Robotics.UniformWorld
    constrainedby Rumoca.Simulation.Robotics.EarthWorld;
  inner Environment world;
  extends Rumoca.Simulation.Robotics.SceneryPage(nPlacedObstacles=world.sceneryPageSize);

  final parameter Integer nLinks=Rig.linkCount;
  parameter Real startHeight(unit="m")=positionENU[3]+Rig.parkedHeight "Initial CG height relative to the world datum";
  input Real throttle(min=0,max=1)=0;
  input Real aileronCommand(unit="rad")=0;
  input Real elevatorCommand(unit="rad")=-0.7588*radiansPerDegree;
  input Real rudderCommand(unit="rad")=0;
  input Real aileronTrim(unit="rad")=0 "Surface bias, positive rolls left";
  input Real elevatorTrim(unit="rad")=0 "Surface bias, positive pitches down";
  input Real rudderTrim(unit="rad")=0 "Rudder bias independent of nosewheel steering";
  input Real flapCommand(min=0,max=1)=0 "ALT FLAPS, normal or extend";
  input Real gearCommand(min=0,max=1)=1;
  input Real canopyCommand(min=0,max=1)=0 "Visual canopy opening fraction";
  input Real speedBrakeCommand(min=0,max=1)=0;
  input Real brakeCommand(min=0,max=1)=1;
  input Real sasCommand(min=0,max=1)=1 "Stability augmentation switch";
  input Real autopilotCommand(min=0,max=1)=0 "Hold current heading and altitude";
  input Real exteriorLightCommand(min=0,max=1)=1 "Enable aircraft exterior lights";
  input Real positionLightCommand(min=0,max=1)=1 "Navigation lights";
  input Real strobeCommand(min=0,max=1)=1 "Anti-collision beacon";
  input Real recognitionCommand(min=0,max=1)=1 "Inlet recognition light brightness";
  input Real engineCutoffCommand(min=0,max=1)=1 "Simulated complete loss of thrust";
  output Real airspeed(unit="m/s")=aircraft.plant.state[1];
  output Real heightAboveAirport(unit="m")=aircraft.heightAboveTerrain;
  output Real altitudeMSL(unit="m")=aircraft.plant.state[12];
  output Real speedBrakeAngle(unit="rad")=aircraft.speedBrakeAngle;
  output Real mainWheelLoad(unit="N")=aircraft.mainWheelLoad;
  output Real wheelLoad(unit="N")=aircraft.wheelLoad;
  output Real exhaustPower(unit="1")=aircraft.enginePower/100;
  output Real afterburner(unit="1")=max(0,2*exhaustPower-1);
  output Real jetIntensity(unit="1")=max(0,1-engineCutoffCommand)*min(1,
    0.09+0.68*exhaustPower+0.23*afterburner) "Plume refraction and near-field engine vibration";
  output Real nozzleOpening(unit="1")=min(1,afterburner) "Visual interpolation from dry to expanded nozzle";
  output Real wingVapor(unit="1")=min(1,max(0,(abs(aircraft.plant.state[2])-0.10)/0.20))
    *min(1,max(0,(airspeed-85)/60));
  output Real damage(unit="1")=aircraft.damage;
  input Real overWater[4]=zeros(4) "Mapped water below body, nose, left and right wheels";
  output Real grassContact[3]=zeros(3) "Fraction of each wheel patch on grass";
  discrete output Real ditchTime(unit="s",start=-1,fixed=true);
  output Real crashTime(unit="s")=if ditchTime>=0 then ditchTime else aircraft.crashTime;
  output Real mach(unit="1")=airspeed/(metresPerFoot*sqrt(
    1.4*1716.3*(if altitudeFeet>35000 then 390 else 519*(1-0.703e-5*altitudeFeet))));
  output Real transonicVapor(unit="1")=max(0,1-abs(mach-0.99)/0.12)^2;
  output Real shockSlope(unit="1")=if mach>1 then 1/sqrt(max(0.01,mach^2-1)) else 0;
  output Real sasAuthority(unit="1")=sas.authority;
  output Real autopilotEngaged(unit="1")=autopilot.engaged;
  output Real exteriorPower=if exteriorLightCommand>0.5 and crashTime<0 then 1 else 0;
  output Real navigationLight=positionLightCommand*exteriorPower;
  output Real recognitionLight=recognitionCommand*exteriorPower;
  output Real strobeLight=if noEvent(mod(time,1.12)<0.075) then strobeCommand*exteriorPower else 0;
  output Real landingLight=noEvent(if aircraft.gearExtension>0.98 and (wheelLoad<4000 or throttle>0.45) then exteriorPower else 0);
  output Real taxiLight=noEvent(if aircraft.gearExtension>0.98 and wheelLoad>=4000 and throttle<=0.45 then exteriorPower else 0);
  output Real hudHeading=mod(aircraft.trueHeading/radiansPerDegree,360);
  output Real hudPitch=pitch/radiansPerDegree;
  output Real hudBank=bank;
  output Real hudHorizon=0.5+Rig.hudProjection*tan(min(1.2,max(-1.2,pitch)));
  output Real hudLadderSpacing=Rig.hudProjection*tan(5*radiansPerDegree);
  output Real hudFlightPathX=0.5+Rig.hudProjectionX*aircraft.plant.velocityBody[2]/hudForward;
  output Real hudFlightPathY=0.5+Rig.hudProjection*aircraft.plant.velocityBody[3]/hudForward;
  output Real flightPathAngle(unit="rad")=atan2(climbRate,sqrt(max(0,airspeed^2-climbRate^2)));
  output Real noseWheelAngle(unit="rad")=aircraft.wheelSteer;
  output Real angleOfAttack(unit="rad")=aircraft.plant.state[2];
  output Real leadingEdgeAngle(unit="rad")=aircraft.leadingEdgeAngle;
  output Real leftFlaperon(unit="rad")=aircraft.flaperonAngles[1];
  output Real rightFlaperon(unit="rad")=aircraft.flaperonAngles[2];
  output Real flapExtension(unit="1")=aircraft.flapExtension;
  output Real landingGearExtension(unit="1")=aircraft.gearExtension;
  output Real leftWingDamage(unit="1")=aircraft.surfaceDamage[1];
  output Real rightWingDamage(unit="1")=aircraft.surfaceDamage[2];
  output Real leftStabilatorDamage=aircraft.surfaceDamage[3];
  output Real rightStabilatorDamage=aircraft.surfaceDamage[4];
  output Real finDamage=aircraft.surfaceDamage[5];
  output Real noseGearIntegrity(unit="1")=aircraft.wheelIntegrity[1];
  output Real leftGearIntegrity(unit="1")=aircraft.wheelIntegrity[2];
  output Real rightGearIntegrity(unit="1")=aircraft.wheelIntegrity[3];
  output Real collisionProbes[Rig.airframeProbeCount,4]=
    cat(2,aircraft.probePosition,transpose({aircraft.probeRadius}));
  output Real collisionWheels[3,4]=cat(2,aircraft.wheelContactPosition,transpose({Rig.wheelRadii}));

  System aircraft(
    final id=1,
    final meshId=1,
    spawn(positionENU=positionENU,heading=heading),
    final nObstacles=world.collision.nBoxes+nPlacedObstacles,
    obstacles=cat(1,world.collision.boxes,placedObstacles),
    final useLandingGear=true,
    grass=grassContact,
    throttle=throttle,
    aileronCommand=sas.command[1]+autopilot.command[1]-aileronCommand+aileronTrim,
    elevatorCommand=sas.command[2]+autopilot.command[2]-elevatorCommand+elevatorTrim,
    rudderCommand=sas.command[3]+autopilot.command[3]-rudderCommand+rudderTrim,
    steeringCommand=-rudderCommand,
    engineCutoff=if ditchTime>=0 then 1 else engineCutoffCommand,
    flapCommand=flapCommand,
    gearCommand=if wheelLoad>4000 then 1 else gearCommand,
    canopyCommand=canopyCommand,
    speedBrakeCommand=speedBrakeCommand,
    brakeCommand=brakeCommand);
  Rumoca.Simulation.Systems.Render render(final nEntities=1,final maxLinks=nLinks);
protected
  Real altitudeFeet=aircraft.plant.state[12]/metresPerFoot;
  Real bank=aircraft.plant.state[4];
  Real pitch=aircraft.plant.state[5];
  Real hudForward(unit="m/s")=max(1,aircraft.plant.velocityBody[1]);
  Real climbRate(unit="m/s")=-aircraft.plant.velocityNED[3];
  Autopilot autopilot(enable=autopilotCommand*sasCommand,
    initialHeading=heading,initialAltitude=world.altitudeDatum+startHeight,
    state=aircraft.plant.state,climbRate=climbRate,heightAboveGround=heightAboveAirport,
    pilot={aileronCommand,elevatorCommand,rudderCommand});
  StabilityAugmentation sas(enable=sasCommand,airspeed=airspeed,wheelLoad=wheelLoad,
    alpha=aircraft.plant.state[2],bodyRate=aircraft.plant.state[7:9],
    pilot={aileronCommand,elevatorCommand,rudderCommand});

equation
  when (overWater[1]>0.5 and heightAboveAirport<0.8) or
       (overWater[2]>0.5 and aircraft.wheelLoads[1]>0) or
       (overWater[3]>0.5 and aircraft.wheelLoads[2]>0) or
       (overWater[4]>0.5 and aircraft.wheelLoads[3]>0) then
    ditchTime=time;
  end when;
  connect(aircraft.rendered,render.entities[1]);
  annotation(experiment(StopTime=15,Interval=0.02));
end Flight;
