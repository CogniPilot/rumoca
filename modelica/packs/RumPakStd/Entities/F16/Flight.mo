within RumPakStd.Entities.F16;
model Flight "Piloted F-16 in an Earth world. Game-quality, low-fidelity model for game purposes only. Unsuitable for flight training, operational planning, weapons evaluation, or real-world use."
  extends Rumoca.Simulation.Robotics.Placement;
  replaceable model Environment=Rumoca.Simulation.Robotics.UniformWorld
    constrainedby Rumoca.Simulation.Robotics.EarthWorld;
  inner Environment world;
  extends Rumoca.Simulation.Robotics.SceneryPage(nPlacedObstacles=world.sceneryPageSize);

  final parameter Integer nLinks=Rig.linkCount;
  parameter Boolean useSurrogate=false "Use the reduced plant and 5 Hz auxiliary sampling" annotation(Evaluate=true);
  parameter Real startHeight(unit="m")=positionENU[3]+Rig.parkedHeight "Initial CG height relative to the world datum";
  parameter Real startGroundHeight(unit="m")=positionENU[3] "Launch terrain elevation relative to the world datum";
  input Real hitDamage[7](each min=0,each max=1)=zeros(7) "Optional game losses on five surfaces, engine and tank";
  input Real fuelServiceRequest=0 "Set half or full internal fuel while parked";
  input Real throttle(min=0,max=1)=0;
  input Real aileronCommand(unit="rad")=0;
  input Real elevatorCommand(unit="rad")=-0.7588*radiansPerDegree;
  input Real rudderCommand(unit="rad")=0;
  input Real aileronTrim(unit="rad")=0 "Surface bias, positive rolls left";
  parameter Real trimDatum(unit="rad")=0 "Elevator bias about which the pilot adjusts trim";
  input Real elevatorTrim(unit="rad")=0 "Surface bias, positive pitches down";
  input Real rudderTrim(unit="rad")=0 "Rudder bias independent of nosewheel steering";
  input Real flapCommand(min=0,max=1)=0 "ALT FLAPS, normal or extend";
  input Real gearCommand(min=0,max=1)=1;
  input Real canopyCommand(min=0,max=1)=0 "Visual canopy opening fraction";
  input Real speedBrakeCommand(min=0,max=1)=0;
  input Real brakeCommand(min=0,max=1)=1;
  input Real sasCommand(min=0,max=1)=1 "Stability augmentation switch";
  input Real headingHoldCommand(min=0,max=1)=0;
  input Real altitudeHoldCommand(min=0,max=1)=0;
  input Real autopilotCommand(min=0,max=1)=0 "Hold current heading and altitude";
  input Real exteriorLightCommand(min=0,max=1)=1 "Enable aircraft exterior lights";
  input Real positionLightCommand(min=0,max=1)=1 "Navigation lights";
  input Real strobeCommand(min=0,max=1)=1 "Anti-collision beacon";
  input Real recognitionCommand(min=0,max=1)=1 "Inlet recognition light brightness";
  input Real engineCutoffCommand(min=0,max=1)=1 "Simulated complete loss of thrust";
  output Real airspeed(unit="m/s")=aircraft.trueAirspeed;
  output Real bodyRates[3](each unit="rad/s")=aircraft.bodyRates;
  output Real heightAboveAirport(unit="m")=aircraft.heightAboveTerrain;
  output Real altitudeMSL(unit="m")=aircraft.altitudeMSL;
  output Real groundSpeed(unit="m/s")=aircraft.groundSpeed;
  output Real calibratedAirspeed(unit="m/s")=calibratedSpeed(mach,altitudeMSL);
  output Real landingRoll(unit="m")=rollout.distance;
  output Real touchdownSpeed(unit="m/s")=rollout.touchdown;
  output Real canopyOpening(unit="1")=aircraft.canopyOpening;
  output Real speedBrakeAngle(unit="rad")=aircraft.speedBrakeAngle;
  output Real mainWheelLoad(unit="N")=aircraft.mainWheelLoad;
  output Real wheelLoad(unit="N")=aircraft.wheelLoad;
  output Real grossMass(unit="kg")=aircraft.grossMass;
  output Real endurance(unit="s")=if fuelFlow>1e-5 then fuelRemaining/max(1e-5,fuelFlow) else 0
    "Time to empty at the instantaneous flow";
  output Real fuelRemaining(unit="kg")=aircraft.fuelRemaining;
  output Real fuelFlow(unit="kg/s")=aircraft.fuelFlow;
  output Real lowFuelAlert=if advisories.call==1 then 1 else 0;
  output Real holdOffAlert=if advisories.call==2 then 1 else 0;
  output Real altitudeAlert=if advisories.call==3 then 1 else 0;
  output Real airSpeedAlert=if advisories.call==4 then 1 else 0;
  output Real overSpeedAlert=if advisories.call==5 then 1 else 0;
  output Real gearSpeedAlert=advisories.gearSpeed;
  output Real machSpeedAlert=advisories.machSpeed;
  output Real airframeSpeedAlert=overSpeedAlert-gearSpeedAlert-machSpeedAlert;
  output Real engineOutAlert=if advisories.call==6 then 1 else 0;
  output Real gearAlert=if advisories.call==7 then 1 else 0;
  output Real terrainAlert=if advisories.call==8 then 1 else 0;
  output Real stallAlert=if advisories.call==9 then 1 else 0;
  output Real pullUpAlert=if advisories.call==10 then 1 else 0;
  output Real exhaustPower(unit="1")=aircraft.enginePower/100;
  output Real afterburner(unit="1")=max(0,2*exhaustPower-1);
  output Real jetIntensity(unit="1")=aircraft.fuelAvailable*min(1,
    0.09+0.68*exhaustPower+0.23*afterburner) "Plume refraction and near-field engine vibration";
  output Real turbineAngle(unit="rad")=aircraft.shaftAngle;
  output Real fanAngle(unit="rad")=aircraft.shaftAngle;
  output Real nozzleOpening(unit="1",start=0,fixed=true) "Normalized nozzle petal travel";
  output Real wingVapor(unit="1")=min(1,max(0,(abs(aircraft.incidence)-0.10)/0.20))
    *min(1,max(0,(airspeed-85)/60));
  output Real damage(unit="1")=aircraft.damage;
  input Real overWater[4]=zeros(4) "Mapped water below body, nose, left and right wheels";
  output Real grassContact[3]=zeros(3) "Fraction of each wheel patch on grass";
  discrete output Real ditchTime(unit="s",start=-1,fixed=true);
  output Real crashTime(unit="s")=if ditchTime>=0 then ditchTime else aircraft.crashTime;
  output Real mach(unit="1")=aircraft.mach;
  output Real transonicVapor(unit="1")=max(0,1-abs(mach-0.99)/0.12)^2;
  output Real shockSlope(unit="1")=if mach>1 then 1/sqrt(max(0.01,mach^2-1)) else 0;
  output Real sasAuthority(unit="1")=sas.authority;
  output Real headingHoldActive=autopilot.headingEngaged;
  output Real altitudeHoldActive=autopilot.altitudeEngaged;
  output Real autopilotEngaged(unit="1")=autopilot.engaged;
  output Real exteriorPower=if exteriorLightCommand>0.5 and crashTime<0 then 1 else 0;
  output Real navigationLight=positionLightCommand*exteriorPower;
  output Real recognitionLight=recognitionCommand*exteriorPower;
  output Real strobeLight=if noEvent(mod(time,1.12)<0.075) then strobeCommand*exteriorPower else 0;
  output Real landingLight=noEvent(if aircraft.gearExtension>0.98 then exteriorPower else 0);
  output Real taxiLight=landingLight;
  output Real hudHeading=mod(aircraft.trueHeading/radiansPerDegree,360);
  output Real hudPitch=pitch/radiansPerDegree;
  output Real hudBank=bank;
  output Real hudHorizon=0.5+Rig.hudProjection*tan(min(1.2,max(-1.2,pitch)));
  output Real hudLadderSpacing=Rig.hudProjection*tan(5*radiansPerDegree);
  output Real hudFlightPathX=0.5+Rig.hudProjectionX*aircraft.velocityBody[2]/hudForward;
  output Real hudFlightPathY=0.5+Rig.hudProjection*aircraft.velocityBody[3]/hudForward;
  output Real flightPathAngle(unit="rad")=atan2(climbRate,sqrt(max(0,airspeed^2-climbRate^2)));
  output Real noseWheelAngle(unit="rad")=aircraft.wheelSteer;
  output Real angleOfAttack(unit="rad")=aircraft.incidence;
  output Real leadingEdgeAngle(unit="rad")=aircraft.leadingEdgeAngle;
  output Real leftFlaperon(unit="rad")=aircraft.flaperonAngles[1];
  output Real rightFlaperon(unit="rad")=aircraft.flaperonAngles[2];
  output Real flapExtension(unit="1")=aircraft.flapExtension;
  output Real landingGearExtension(unit="1")=aircraft.gearExtension;
  output Real gearMotion=aircraft.gearMotion;
  output Real gearLocked=aircraft.gearLocked;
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
    final nObstacles=world.collision.nSolids+nPlacedObstacles,
    obstacles=cat(1,world.collision.solids,placedObstacles),
    final useLandingGear=true,
    final useSurrogate=useSurrogate,
    grass=grassContact,
    gameLoss=hitDamage,
    fuelServiceRequest=fuelServiceRequest,
    throttle=throttle,
    aileronCommand=sas.command[1]+autopilot.command[1]-aileronCommand+aileronTrim,
    elevatorCommand=sas.command[2]+autopilot.command[2]-elevatorCommand+elevatorTrim+trimDatum,
    rudderCommand=sas.command[3]+autopilot.command[3]-rudderCommand+rudderTrim,
    stickRight=min(1,max(-1,-aileronCommand/(10*radiansPerDegree))),
    stickForward=min(1,max(-1,(elevatorCommand/radiansPerDegree+0.7588)/8)),
    leverPosition=throttle,
    steeringCommand=-rudderCommand,
    engineCutoff=if ditchTime>=0 then 1 else engineCutoffCommand,
    flapCommand=flapCommand,
    gearCommand=if wheelLoad>4000 then 1 else gearCommand,
    canopyCommand=canopyCommand,
    speedBrakeCommand=speedBrakeCommand,
    brakeCommand=brakeCommand);
  // The match owns visibility and lifetime. These ports supply the six
  // launch poses in the parent ECS frame, including bank and pitch.
  AIM9X sidewinder[6](
    final id={2,3,4,5,6,7}, each final meshId=2,
    each mount(final maxLinks=0,id=aircraft.rendered.id,meshId=aircraft.rendered.meshId,
      nLinks=0,pose(r=aircraft.rendered.pose.r,q=aircraft.rendered.pose.q)),
    final offset=[-2.72,5.07,0.10; -2.72,-5.07,0.10;
                  -2.23,3.96,-0.22; -2.23,-3.96,-0.22;
                  -1.72,2.75,-0.23; -1.72,-2.75,-0.23]);
  Rumoca.Simulation.Systems.Render carried(final nEntities=6);
  Rumoca.Simulation.Systems.Render render(final nEntities=1,final maxLinks=nLinks);
protected
  Real lightOff=aircraft.fuelAvailable*max(0,1-((aircraft.spool-0.20)/0.20)^2);
  Real nozzleDemand=min(1,max(0.61*lightOff,afterburner));
  Real bank=aircraft.bank;
  Real pitch=aircraft.pitch;
  Real hudForward(unit="m/s")=max(1,aircraft.velocityBody[1]);
  Real climbRate(unit="m/s")=aircraft.verticalSpeed;
  LandingRoll rollout(
    final initialClearance=startHeight-startGroundHeight,
    speed=groundSpeed,mainLoad=mainWheelLoad,height=heightAboveAirport);
  Advisories advisories(final period=if useSurrogate then 0.2 else 0.1,
    height=heightAboveAirport,climb=climbRate,speed=calibratedAirspeed,
    mach=mach,alpha=angleOfAttack,
    gear=landingGearExtension,wheelLoad=wheelLoad,fuel=fuelRemaining,
    running=aircraft.fuelAvailable,hold=autopilotEngaged);
  Autopilot autopilot(final smoothOverride=true,
    enable=autopilotCommand*sasCommand,
    holdHeading=headingHoldCommand*sasCommand,holdAltitude=altitudeHoldCommand*sasCommand,
    initialHeading=heading,initialAltitude=world.altitudeDatum+startHeight,
    airspeed=airspeed,bank=bank,pitch=pitch,heading=aircraft.trueHeading,altitude=altitudeMSL,
    climbRate=climbRate,heightAboveGround=heightAboveAirport,
    pilot={aileronCommand,elevatorCommand,rudderCommand});
  StabilityAugmentation sas(enable=sasCommand,airspeed=airspeed,wheelLoad=wheelLoad,
    alpha=angleOfAttack,bodyRate=bodyRates,
    pilot={aileronCommand,elevatorCommand,rudderCommand});

equation
  der(nozzleOpening)=noEvent(min(1.4,max(-1.4,(nozzleDemand-nozzleOpening)/0.125)));
  when (overWater[1]>0.5 and heightAboveAirport<0.8) or
       (overWater[2]>0.5 and aircraft.wheelLoads[1]>0) or
       (overWater[3]>0.5 and aircraft.wheelLoads[2]>0) or
       (overWater[4]>0.5 and aircraft.wheelLoads[3]>0) then
    ditchTime=time;
  end when;
  connect(aircraft.rendered,render.entities[1]);
  for slot in 1:6 loop
    connect(sidewinder[slot].rendered,carried.entities[slot]);
  end for;
  annotation(experiment(StopTime=15,Interval=0.02));
end Flight;
