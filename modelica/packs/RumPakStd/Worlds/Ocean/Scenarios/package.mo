within RumPakStd.Worlds.Ocean;
package Scenarios "The Ocean world with its vehicles and Systems placed: one local vehicle per runtime"
  partial model Mission "The Ocean world, the race course and the sea inputs of one runtime; a Scenario adds its vehicle"
    parameter Real prevailingBearing=atan2(4,10);
    input Real seaClockOffset(start=0),omitWake(start=0),peerWake[4,38](each start=0),windAnchor[5](each start=0);
    input Real windSpeed(start=11),windBearing(start=prevailingBearing),seaState,epoch;
    input Real raceStart=0;
    input Real courseBuoyCount=0,courseLayout[9,2]=zeros(9,2);
    input Real courseLength=0,courseRoute[32,3]=zeros(32,3),courseFinish[2]={1,9};
    input Real useFleetCourse=0,fleetBuoys[8,10]=zeros(8,10),fleetCommittee[12]=zeros(12);
    Real focus[3] "Where the local vehicle is: the world's sea grid follows it, ENU [m]";
    Real committeeLoad[6] "The local vehicle's load on the committee launch";
    inner RumPakStd.Worlds.Ocean.World world(prevailingBearing=prevailingBearing,
      seaClockOffset=seaClockOffset,omitWake=omitWake,peerWake=peerWake,windAnchor=windAnchor,
      windSpeed=windSpeed,windBearing=windBearing,seaState=seaState,epoch=epoch,
      focus=focus,windProbe=focus[1:2],hullHeading=0,hullHeel=0,hullPitch=0,
      hullBeam=zeros(7),hullSeparation=0,hullVolume=zeros(2,6));
    RumPakStd.Worlds.Ocean.Regatta race(useFleetCourse=useFleetCourse,fleetBuoys=fleetBuoys,fleetCommittee=fleetCommittee,
      courseBuoyCount=courseBuoyCount,courseLayout=courseLayout,courseLength=courseLength,
      courseRoute=courseRoute,courseFinish=courseFinish,
      mooringWind=windSpeed*{cos(windBearing),sin(windBearing)},mooringCurrent=world.boatWater.meanFlow[1:2],
      racerState=zeros(11),hullStations=zeros(7),hullWidths=zeros(7),hullOffset=0,seaClockOffset=seaClockOffset,
      swellK=world.swellK,swellBearing=world.swellBearing,swellOmega=world.swellOmega,landingReaction=committeeLoad,
      driftEast=world.waves.driftE,driftNorth=world.waves.driftN,
      tide=world.boatWater.tide,swellHeight=world.swell[1],windBearing=prevailingBearing,utc=epoch+time,raceStart=raceStart,
      east=focus[1],north=focus[2]);
  end Mission;

  model WildlifeSwim "A wildlife player in the shared sea and weather"
    extends Mission;
    input Real animalPosition[3](start={-5,0,0}) "ENU position of the local swimmer";
  equation
    focus=animalPosition;
    committeeLoad=zeros(6);
  end WildlifeSwim;

  model DroneFlight "RDD2 with marine weather, immersion and landing contact"
    extends Mission(world(collision(
      nIslandStructures=size(islandStructures,1),nIslandTrunks=size(islandTrunks,1),
      islandStructures=islandStructures,islandTrunks=islandTrunks)));
    input Real flightManual(start=1),flightPilot[4],motorCut;
    input Real flightMode(start=0),racePilot(start=0);
    input Real autoLand=0,landingCue[6]=zeros(6),landingRange[2]=zeros(2);
    input Real station[2](start={-5,0});
    input Real stationUp=5 "Autonomous waypoint altitude in ENU metres";
    input Real peerDeck[14] "Active, catamaran flag, then ENU deck state";
    input Real rotorWakeTraffic[4,12]=zeros(4,12),droneTraffic[4,14]=zeros(4,14);
    input Real vesselDecks[4,14]=zeros(4,14) "Nearby surface vessel deck pose and twist";
    input Real islandStructures[320,13]=zeros(320,13),islandTrunks[40,7]=zeros(40,7);
    RumPakStd.Entities.Rdd2.Rdd2Survey drone(islandPad=RumPakStd.Worlds.Ocean.Harbor.islandPad,
      autoLand=autoLand,landingCue=landingCue,landingRange=landingRange,vesselDecks=vesselDecks,rotorWakeTraffic=rotorWakeTraffic,droneTraffic=droneTraffic,flightMode=flightMode,gpsDropout=0,sailDeckEnabled=peerDeck[1],isCatamaran=peerDeck[2],sailDeckState=peerDeck[3:14],
      movingPanels=world.landing.panels,panelSpeed=world.landing.speed,
      islandStructures=world.collision.islandStructures,islandTrunks=world.collision.islandTrunks,
      deckEnabled=1,deckState=race.deckState,windENU=world.wind.droneWind,currentENU=world.boatWater.velocity,
      waterLevel=world.boatWater.surface+probe.elevation[1],pilot=flightManual,forward=flightPilot[1],
      left=flightPilot[2],climb=flightPilot[3],turn=flightPilot[4],raceNavigation=racePilot,
      stationEast=if racePilot>.5 then race.pilotTarget[1] else station[1],stationNorth=if racePilot>.5 then race.pilotTarget[2] else station[2],stationUp=stationUp,motorCut=motorCut);
    RumPakStd.Worlds.Ocean.SurfaceProbe probe(n=1,position={focus[1:2]});
  equation
    focus=drone.position;
    committeeLoad=drone.deckWrench[7:12];
  end DroneFlight;

  model PiccardDive "Submarine with onboard navigation and a shared sea"
    extends Mission;
    input Real imagingSonar(start=0) "Request a sonar ping independently of optical acquisition and mapping";
    input Real idleCamera(start=0),subManual(start=1),subPilot[4],subMode(start=0),subAttitudePilot[2];
    input Real subBallastTrim(start=-1);
    input Real peerCruisers[9,14](each start=0),peerLiftStates[9,2](each start=0);
    input Real animalTraffic[10,9](each start=0),animalJoints[10,4](each start=0);
    input Real mappedCurrent[4](each start=0) "Coverage and local mean ENU current at Piccard";
    input Real stationCurrent[6,4](each start=0) "Coverage and ENU mean velocity at six hull stations";
    input Real scanConstraints[8,10](each start=0) "Local scan contacts for Piccard";
    input Real subFlood(start=0) "Trip Piccard power and open the flooded housing";
    output Real subFloodState[4]=sub.floodState;
    input Real subHoist[8](each start=0),subHoistUp[3](start={0,0,1});
    input Real subHoistQuaternion[4](each start=0),subHoistAngularVelocity[3](each start=0);
    RumPakStd.Worlds.Ocean.Piccard sub(imagingSonar=imagingSonar,idleCamera=idleCamera,mappedCurrent=mappedCurrent,stationCurrent=stationCurrent,animalTraffic=animalTraffic,animalJoints=animalJoints,flood=subFlood,peerCruisers=peerCruisers,peerLiftStates=peerLiftStates,hoist=subHoist,hoistUp=subHoistUp,hoistQuaternion=subHoistQuaternion,
      hoistAngularVelocity=subHoistAngularVelocity,scanConstraints=scanConstraints,seaClockOffset=seaClockOffset,seaState=seaState,windSpeed=windSpeed,windDirection=windBearing,
      manual=subManual,pilot=subPilot,manualMode=subMode,attitudePilot=subAttitudePilot,ballastTrim=subBallastTrim,
      hullSurfaceOffset=receivers.elevation[1],propSurfaceOffset=receivers.elevation[2:7]);
    Real receiverPosition[7,2];
    RumPakStd.Worlds.Ocean.SurfaceProbe receivers(n=7,position=receiverPosition);
  equation
    focus=sub.position;
    committeeLoad=zeros(6);
    receiverPosition[1,:]=sub.position[1:2];
    receiverPosition[2:7,:]=sub.propPosition[:,1:2];
  end PiccardDive;

  model WhalerCruise "Boston Whaler driveable in the Ocean Web harbor"
    extends Mission(race(bowSites=[1.39,.72,-.28;1.39,-.72,-.28],racerState={1,boat.yaw,boat.roll,-boat.pitch,boat.z,
      boat.velocityENU[1],boat.velocityENU[2],boat.yawRate,boat.vertical,boat.rollRate,-boat.pitchRate},
      hullStations=boat.hullStations,hullWidths=2*boat.halfStripBeam),world(localHull=true,hullHeading=boat.yaw,hullHeel=boat.roll,hullPitch=boat.pitch,
      stations=boat.hullStations,hullBeam=boat.halfStripBeam,hullSeparation=.50,hullVolume=boat.stripVolume,
      collision(nShells=1,nSites=42,sites={cat(2,boat.hull,fill(280.0,42,1))})));
    output Real bowSources[14,6]=boat.hullWake.sources,bowSpeed[2]=boat.hullWake.velocity,bowFrame[4]=boat.hullWake.frame;
    output Real sternFoamTrail[44,4]=boat.hullWake.foam;
    output Real buoyancyLoads[4,6]=boat.buoyancyLoads,propulsorLoads[1,6]=boat.propulsorLoads;
    output Real inertiaState[7]=boat.inertiaState;
    parameter Real initialEast=3,initialNorth=-15,initialHeading=1.5;
    parameter Real mass=1256,waterplaneArea=7.6,shaftPower=112000;
    parameter Real initialRoll=0,initialPitch=0,initialBilgeLitres=0;

    input Real throttleLever(start=0),helmLever(start=0),lowerAnchor(start=0),bilgePump(start=0);
    output Real boatPose[6]=boat.boatPose,engine[4]=boat.engine;
    output Real starterRemaining=boat.starterRemaining,engineIdleTime=boat.engineIdleTime;
    output Real engineOffAfter=boat.engineOffAfter,engineRunning=boat.powerplant.engineRunning;
    output Real fuelState[6]=boat.fuelState,bilgeState[4]=boat.bilgeState;
    output Real anchorState[12],anchorHolding[2],anchorGuide[2,3]=boat.anchor.guide;
    output Real propellerWetFraction=boat.propellerWetFraction,propellerDepth=boat.propellerDepth;
    output Real contactHull[42,3]=boat.hull;
    output Integer contactFaces[80,3]=boat.hullFaces;
    RumPakStd.Worlds.Ocean.Whaler boat(id=0,meshId=1,mass=mass,waterplaneArea=waterplaneArea,shaftPower=shaftPower,
      initialEast=initialEast,initialNorth=initialNorth,initialHeading=initialHeading,
      initialRoll=initialRoll,initialPitch=initialPitch,initialBilgeLitres=initialBilgeLitres,
      throttleLever=throttleLever,helmLever=helmLever,bilgePump=bilgePump,lowerAnchor=lowerAnchor,omitWake=omitWake);
    Rumoca.Simulation.Systems.Render render(nEntities=1);
  equation
    connect(boat.collider,world.vesselShells[1]);
    connect(boat.rendered,render.entities[1]);
    focus=boat.boatPose[1:3];
    committeeLoad=zeros(6);
    anchorHolding={boat.anchor.embedment,boat.anchor.tension};
    anchorState=cat(1,boat.anchor.position,boat.anchor.orientation,boat.bowRollerPositionENU,{boat.anchor.paid,boat.anchor.grounded});
  end WhalerCruise;

  model SeaRayCruise "2025 Sea Ray Sundancer 320 with twin sterndrives"
    extends Mission(race(bowSites=[1.65,.62,-.46;1.65,-.62,-.46],racerState={1,boat.yaw,boat.roll,boat.pitch,boat.z,der(boat.east),der(boat.north),boat.yawRate,boat.vertical,boat.rollRate,boat.pitchRate},
      hullStations=boat.cruiserStations,hullWidths=2*boat.halfStripBeam),world(localHull=true,hullHeading=boat.yaw,hullHeel=boat.roll,hullPitch=boat.pitch,
      waves(pressureLoad=boat.planingLift),
      stations=boat.cruiserStations,hullBeam=boat.halfStripBeam,hullSeparation=boat.stripOffset,hullVolume=boat.stripVolume,
      collision(nShells=1,nSites=368,sites={boat.contactSites})));
    // Brochure displacement is 6,890 kg water-ready, including both drives.
    parameter Real referenceMass=6890;
    parameter Real cruiserStations[7]={-3.74,-2.77,-1.54,-.15,1.34,3.12,5.48};
    parameter Real halfStripBeam[7]={.61,.75,.80,.80,.71,.57,.012};
    parameter Real displacementFraction[6]={.15,.20,.23,.21,.15,.06};
    parameter Real addedHeaveMass=4800,rollInertia=11500,pitchInertia=65000 "Estimated wet inertias in kg and kg.m2";
    parameter Real initialEast=3,initialNorth=-15,initialHeading=1.5;
    output Real bowSources[14,6]=boat.bowSources;
    output Real bowSpeed[2]=boat.bowSpeed;
    output Real bowFrame[4]=boat.bowFrame;
    output Real sternFoamTrail[44,4]=boat.sternFoamTrail;
    input Real throttleLever(start=0) "Astern -1 through neutral to ahead 1";
    input Real helmLever(start=0) "Positive port helm";
    input Real driveMode(start=0) "Linked, opposing screws, joystick";
    input Real autoTabs(start=1),tabCommand[2](each start=0);
    output Real driveState[9]=boat.driveState;
    output Real dynamicSupport=boat.dynamicSupport;
    input Real startEncounter(start=0);
    input Real lowerAnchor(start=0),wiperSwitch(start=0);
    input Real peerSubs[9,14](each start=0) "Nearby free-swimming Piccard poses and twists";
    output Real peerHullWrench[6]=boat.peerHullWrench;
    input Real droneLandingLoad[6]=zeros(6) "Force and moment on the cruiser from a landed drone in ENU";
    output Real landingDeck[12]=boat.landingDeck;
    parameter Real initialHoistLevel(min=0,max=1)=1 "Hoist stroke at launch, stowed inboard by default";
    input Real sternLiftGoal(start=1) "Commanded stroke end, 0 lowered or 1 raised";
    input Real sternLiftOccupied(start=0) "Owner-confirmed Piccard aboard";
    output Real sternLiftState[2]=boat.sternLiftState;
    output Real sternLiftPose[15]=boat.sternLiftPose;
    output Real sternLiftBottomPose[15]=boat.sternLiftBottomPose;
    output Real sternLiftWrench[6]=boat.sternLiftWrench;
    parameter Real liftFormCd(min=0)=1.2, liftForkExposure(min=0,max=1)=.70
      "Estimated bluff-member drag coefficient and fore-aft wake shielding of the four tines";
    output Real liftWaterWrench[6]=boat.liftWaterWrench;
    output Real sternHoistCable[8]=boat.sternHoistCable;
    output Real sternHoistSeated=boat.sternHoistSeated;
    output Real anchorGuide[2,3]=boat.anchorGuide;
    output Real anchorState[12]=boat.anchorState;
    input Real bilgePump(start=0);
    output Real bilgeState[4]=boat.bilgeState;
    output Real wiperAngle=boat.wiperAngle;
    output Real anchorHolding[2]=boat.anchorHolding;
    input Real encounterTargets[RumPakStd.Worlds.Ocean.BreakwaterEncounter.targetCount,7]=zeros(RumPakStd.Worlds.Ocean.BreakwaterEncounter.targetCount,7);
    output Real encounterShark[10]=boat.encounterShark;
    output Real structuralImpact[8]=boat.structuralImpact;
    output Real hullIntegrity[6]=boat.hullIntegrity;
    output Real flooding[6,5]=boat.flooding;
    output Real damagePanels[6,3]=boat.damagePanels;
    output Real encounterHealth[RumPakStd.Worlds.Ocean.BreakwaterEncounter.targetCount,2]=boat.encounterHealth;
    output Real boatDamage[3]=boat.boatDamage;
    input Real traffic[4,9](each start=0) "Peer surface vessel states";
    input Real trafficTilt[4,2]=zeros(4,2),npcTilt[5,2]=zeros(5,2);
    input Real npcVessels[5,9]=zeros(5,9);
    input Real swimmerWater[15](each start=0) "Local swimmer-wave elevations at twelve hull panels, centre elevation, forward and port slopes";
    input Real animalJoints[10,4]=zeros(10,4);
    input Real animalTraffic[10,9](each start=0);
    input Real animals[2,6](each start=0);
    output Real boatPose[6]=boat.boatPose;
    output Real engine[4]=boat.engine;
    parameter Real engineOffAfter=10 "Neutral time before the starter is required again [s]";
    parameter Real engineCrankTime=1 "Starter engagement time [s]";
    output Real engineIdleTime=boat.engineIdleTime;
    output Real starterRemaining=boat.starterRemaining;
    output Real fuelState[6]=boat.fuelState;
    output Real engineRunning=boat.engineRunning;
    output Real inertiaState[7]=boat.inertiaState;
    parameter Real shaftRpmAhead=2900,shaftRpmAstern=1100 "Governed shaft speed limits [rev/min]";
    output Real propellerWetFraction=boat.propellerWetFraction;
    output Real driveGeometry[5]=boat.driveGeometry;
    output Real propulsorLoads[2,6]=boat.propulsorLoads;
    output Real peerForce[3]=boat.peerForce;
    output Real peerContact[4]=boat.peerContact;
    output Real sceneForce[3]=boat.sceneForce;
    output Real sceneContact[6]=boat.sceneContact;
    output Real committeeReaction[3]=boat.committeeReaction;
    output Real shoreWrench[6]=boat.shoreWrench;
    RumPakStd.Worlds.Ocean.SeaRay boat(omitWake=omitWake,raceLoad=race.racerLoad,
      driveMode=driveMode,autoTabs=autoTabs,tabCommand=tabCommand,
      committeeVessel={1,race.committeeEast,race.committeeNorth,race.deckState[4],race.deckState[7],race.deckState[8],race.deckState[12],race.launchPose[1],3},
      committeeTilt={race.launchPose[2],-race.launchPose[3]},
      referenceMass=referenceMass,cruiserStations=cruiserStations,halfStripBeam=halfStripBeam,displacementFraction=displacementFraction,addedHeaveMass=addedHeaveMass,rollInertia=rollInertia,pitchInertia=pitchInertia,initialEast=initialEast,initialNorth=initialNorth,initialHeading=initialHeading,throttleLever=throttleLever,helmLever=helmLever,startEncounter=startEncounter,lowerAnchor=lowerAnchor,wiperSwitch=wiperSwitch,peerSubs=peerSubs,droneLandingLoad=droneLandingLoad,initialHoistLevel=initialHoistLevel,sternLiftGoal=sternLiftGoal,sternLiftOccupied=sternLiftOccupied,liftFormCd=liftFormCd,liftForkExposure=liftForkExposure,bilgePump=bilgePump,encounterTargets=encounterTargets,traffic=traffic,trafficTilt=trafficTilt,npcTilt=npcTilt,npcVessels=npcVessels,swimmerWater=swimmerWater,animalJoints=animalJoints,animalTraffic=animalTraffic,animals=animals,engineOffAfter=engineOffAfter,engineCrankTime=engineCrankTime,shaftRpmAhead=shaftRpmAhead,shaftRpmAstern=shaftRpmAstern);
  equation
    connect(boat.collider,world.vesselShells[1]);
    focus=boat.focus; committeeLoad={boat.committeeReaction[1],boat.committeeReaction[2],0,0,0,boat.committeeReaction[3]};
  end SeaRayCruise;

  partial model Race "The Ocean world centred on the local sailboat, the race course, and the sailboat's hull-water coupling"
    parameter Boolean hobie=true "Choose the hull configuration at translation";
    parameter Rumoca.Marine.Sailing.Fidelity fidelity=Rumoca.Marine.Sailing.Fidelity.Detailed
      "Default for the rig fidelity switches";
    parameter Boolean rigidStays=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
      "Use straight fixed stays and omit wire loads and halyard adjustment";
    parameter Boolean fixedSheets=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
      "Use commanded sail angles and omit elastic sheet and traveler dynamics";
    parameter Boolean rigidMast=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
      "Omit mast bending while retaining rotation at the step";
    parameter Real prevailingBearing=atan2(4,10);
    input Real seaClockOffset(start=0) "Shared incident sea time minus vehicle simulation time [s]";
    input Real omitWake(start=0);
    input Real peerWake[4,38](each start=0);
    input Real windAnchor[5](each start=0);
    input Real windSpeed(start=11),windBearing(start=prevailingBearing),seaState,epoch;
    input Real raceStart=0,finishAllowed=1;
    input Real courseBuoyCount=0,courseLayout[9,2]=zeros(9,2);
    input Real courseLength=0,courseRoute[32,3]=zeros(32,3),courseFinish[2]={1,9};
    input Real useFleetCourse=0,fleetBuoys[8,10]=zeros(8,10),fleetCommittee[12]=zeros(12);
    input Real vmgPenaltySide=1 "Signed direction of the current penalty turn";
    input Real jibHalyardInput=.55;
    input Real sailingManual(start=1),rudder,trim,vang(start=.5),downhaul(start=.5),outhaul(start=.65),deckManual,mainCar,jibCar,jibSheet;
    input Real learnedSailing=0;
    input Real manualJibAssist(start=1);
    input Real mainsheetCommand=-1,jibSheetCommand=3;
    input Real sailVortexLattice=0 "Use steady vortex-lattice aerodynamics for the local boat";
    input Real ballastManual,ballastX,ballastY,traffic[4,9];
    input Real trafficTilt[4,2]=zeros(4,2),npcTilt[5,2]=zeros(5,2);
    input Real npcVessels[5,9]=zeros(5,9);
    input Real collisionRank=0 "Stable tie breaker for exactly coincident boats";
    input Real trafficRigCapsules[4,28,7]=zeros(4,28,7),trafficRigVertices[4,64,3]=zeros(4,64,3),trafficRigRates[4,3]=zeros(4,3);
    input Real sceneRigCapsules[6,28,7]=zeros(6,28,7),sceneRigVertices[6,64,3]=zeros(6,64,3),sceneRigRates[6,3]=zeros(6,3);
    Real raceMarks[3,2];
    output Real bowSources[14,6]=boat.bowSources,bowSpeed[2]=boat.bowSpeed,bowFrame[4]=boat.bowFrame;
    output Real surfaceSections[2,6]=boat.surfaceSections;
    output Real hydroSurfaceProbes[2,boat.hydroPanelCount,3]=boat.hydroSurfaceProbes;
    Real sailLandingWrench[6],committeeLandingWrench[6],windProbe[2];
    input Real swimmerWater[15](each start=0) "Local swimmer-wave elevations at twelve hull panels, centre elevation, forward and port slopes";
    input Real animalJoints[10,4]=zeros(10,4);
    input Real animalTraffic[10,9](each start=0);
    input Real animals[2,6](each start=0);
    RumPakStd.Worlds.Ocean.Sailboat boat(fidelity=fidelity,rigidStays=rigidStays,fixedSheets=fixedSheets,rigidMast=rigidMast,
      hobie=hobie,omitWake=omitWake,finishAllowed=finishAllowed,raceMarks=raceMarks,
      swimmerWater=swimmerWater,animalJoints=animalJoints,animalTraffic=animalTraffic,animals=animals,
      droneLoad=sailLandingWrench+race.racerLoad,
      raceGoal=cat(1,{1},if boat.clearingPenalty>.5 then boat.penaltyTarget else race.pilotTarget),
      tacticalCourse={boat.penaltyTurning,boat.heading+.64*vmgPenaltySide,1},
      manualHelm=sailingManual,
      rudderInput=rudder,
      trimInput=trim,
      vangInput=vang,
      downhaulInput=downhaul,
      outhaulInput=outhaul,
      learnedSailing=learnedSailing,
      sailVortexLattice=sailVortexLattice,
      mainsheetCommand=mainsheetCommand,
      jibSheetCommand=jibSheetCommand,
      deckManual=deckManual,
      jibHalyardInput=jibHalyardInput,
      mainCarInput=mainCar,
      jibCarInput=jibCar,
      jibTrimInput=jibSheet,
      manualJibAssist=manualJibAssist,
      ballastManual=ballastManual,
      ballastCmdX=ballastX,
      ballastCmdY=ballastY,
      traffic=traffic,
      trafficTilt=trafficTilt,
      sceneTilt=cat(1,npcTilt,[race.launchPose[2],-race.launchPose[3]]),
      collisionRank=collisionRank,
      trafficRigCapsules=trafficRigCapsules,
      trafficRigVertices=trafficRigVertices,
      trafficRigRates=trafficRigRates,
      sceneRigCapsules=sceneRigCapsules,
      sceneRigVertices=sceneRigVertices,
      sceneRigRates=sceneRigRates,
      sceneTraffic=cat(1,npcVessels,[1,race.committeeEast,race.committeeNorth,race.deckState[4],race.deckState[7],race.deckState[8],race.deckState[12],race.launchPose[1],3]),
      navigationMarks={{if i<=race.activeBuoys then 1 else 0,race.buoyEast[min(i,race.buoyCapacity)],
        race.buoyNorth[min(i,race.buoyCapacity)],0,0,0,0,0,4} for i in 1:8});
    inner RumPakStd.Worlds.Ocean.World world(prevailingBearing=prevailingBearing,localHull=true,separatePeerSurface=true,
      seaClockOffset=seaClockOffset,omitWake=omitWake,peerWake=peerWake,windAnchor=windAnchor,
      windSpeed=windSpeed,windBearing=windBearing,seaState=seaState,epoch=epoch,
      focus={boat.east,boat.north,boat.heave},windProbe=windProbe,
      hullHeading=boat.heading,hullHeel=boat.heel,hullPitch=boat.pitch,
      stations=boat.stationX,hullBeam=boat.beamHalf,hullSeparation=boat.halfSpacing,hullVolume=boat.sectionVolume,
      collision(nShells=1,nHulls=if hobie then 2 else 0,nHullVertices=96,hulls={boat.dockHulls},
        nHullFaces=188,hullFaces=boat.contacts.pontoonContactFaces));
    RumPakStd.Worlds.Ocean.Regatta race(useFleetCourse=useFleetCourse,fleetBuoys=fleetBuoys,fleetCommittee=fleetCommittee,
      courseBuoyCount=courseBuoyCount,courseLayout=courseLayout,courseLength=courseLength,
      courseRoute=courseRoute,courseFinish=courseFinish,
      mooringWind=windSpeed*{cos(windBearing),sin(windBearing)},mooringCurrent=world.boatWater.meanFlow[1:2],racerState={1,boat.heading,boat.heel,boat.pitch,boat.heave,boat.ve,boat.vn,boat.yawRate,boat.vertical,boat.rollRate,boat.pitchRate},
      bowSites=if hobie then [1.52,1.02,-.31;1.52,-1.02,-.31] else [.64,.36,-.1;.64,-.36,-.1],
      racerBowRig=cat(1,boat.rigContactCapsules[21:22,:],boat.rigContactCapsules[12:13,:]),
      hullStations=boat.stationX,hullWidths=boat.beamHalf,hullOffset=boat.halfSpacing,seaClockOffset=seaClockOffset,swellK=world.swellK,swellBearing=world.swellBearing,swellOmega=world.swellOmega,landingReaction=committeeLandingWrench+{boat.committeeReaction[1],boat.committeeReaction[2],0,0,0,boat.committeeReaction[3]},driftEast=world.waves.driftE,driftNorth=world.waves.driftN,
      tide=world.boatWater.tide,swellHeight=boat.swellAmplitude,windBearing=prevailingBearing,utc=epoch+time,raceStart=raceStart,finishAllowed=finishAllowed,east=boat.east,north=boat.north,
      bowSources=boat.bowSources,bowFrame=boat.bowFrame,bowSpeed=boat.bowSpeed);
  equation
    connect(boat.collider,world.vesselShells[1]);
    raceMarks=[race.pinEast,race.pinNorth;race.markEast[1],race.markNorth[1];race.markEast[2],race.markNorth[2]];
  end Race;

  model MultiVehicleSurvey "Sailboat, Piccard and RDD2 sharing one ocean, contact reactions and survey clock"
    extends Race(world(collision(
      nIslandStructures=size(islandStructures,1),nIslandTrunks=size(islandTrunks,1),
      islandStructures=islandStructures,islandTrunks=islandTrunks)));
    input Real imagingSonar(start=0) "Request a sonar ping independently of optical acquisition and mapping";
    input Real idleCamera(start=0) "Camera and SLAM mode: -1 active, 0 use startup setting, 1 idle";
    input Real subManual(start=1),subPilot[4],subMode(start=0),subAttitudePilot[2],flightManual(start=1),flightPilot[4],motorCut;
    input Real subBallastTrim(start=-1);
    input Real flightMode(start=0),racePilot(start=0),station[2](each start=0);
    input Real stationUp=5 "Autonomous waypoint altitude in ENU metres";
    input Real droneStationHold=0 "Use the selected station instead of escorting the survey submarine";
    input Real autoLand=0,landingCue[6]=zeros(6),landingRange[2]=zeros(2);
    input Real islandStructures[320,13]=zeros(320,13),islandTrunks[40,7]=zeros(40,7);
    input Real peerCruisers[9,14](each start=0),peerLiftStates[9,2](each start=0);
    input Real mappedCurrent[4](each start=0) "Coverage and local mean ENU current at Piccard";
    input Real stationCurrent[6,4](each start=0) "Coverage and ENU mean velocity at six hull stations";
    input Real scanConstraints[8,10](each start=0) "Local scan contacts for Piccard";
    input Real subFlood(start=0) "Trip Piccard power and open the flooded housing";
    output Real subFloodState[4]=sub.floodState;
    input Real subHoist[8](each start=0),subHoistUp[3](start={0,0,1});
    input Real subHoistQuaternion[4](each start=0),subHoistAngularVelocity[3](each start=0);
    RumPakStd.Worlds.Ocean.Piccard sub(imagingSonar=imagingSonar,idleCamera=idleCamera,mappedCurrent=mappedCurrent,stationCurrent=stationCurrent,animalTraffic=animalTraffic,animalJoints=animalJoints,flood=subFlood,peerCruisers=peerCruisers,peerLiftStates=peerLiftStates,hoist=subHoist,hoistUp=subHoistUp,hoistQuaternion=subHoistQuaternion,
      hoistAngularVelocity=subHoistAngularVelocity,scanConstraints=scanConstraints,seaClockOffset=seaClockOffset,seaState=seaState,windSpeed=windSpeed,windDirection=windBearing,
      manual=subManual,pilot=subPilot,manualMode=subMode,attitudePilot=subAttitudePilot,ballastTrim=subBallastTrim,hullSurfaceOffset=receiverWater[1],propSurfaceOffset=receiverWater[2:7]);
    Rumoca.Marine.Environment.HarborWater droneWater(seaClockOffset=seaClockOffset,seaState=seaState,pos=drone.position,windSpeed=windSpeed,windDirection=windBearing);
    input Real rotorWakeTraffic[4,12]=zeros(4,12),droneTraffic[4,14]=zeros(4,14);
    input Real vesselDecks[4,14]=zeros(4,14) "Nearby surface vessel deck pose and twist";
    RumPakStd.Entities.Rdd2.Rdd2Survey drone(islandPad=RumPakStd.Worlds.Ocean.Harbor.islandPad,
      autoLand=autoLand,landingCue=landingCue,landingRange=landingRange,vesselDecks=vesselDecks,rotorWakeTraffic=rotorWakeTraffic,droneTraffic=droneTraffic,flightMode=flightMode,gpsDropout=0,sailDeckEnabled=1,sailDeckState=boat.landingDeck,isCatamaran=if hobie then 1 else 0,deckEnabled=1,deckState=race.deckState,windENU=world.wind.droneWind,currentENU=droneWater.velocity,waterLevel=droneWater.surface+receiverWater[8],
      movingPanels=world.landing.panels,panelSpeed=world.landing.speed,
      islandStructures=world.collision.islandStructures,islandTrunks=world.collision.islandTrunks,
      pilot=flightManual,forward=flightPilot[1],left=flightPilot[2],climb=flightPilot[3],turn=flightPilot[4],
      stationEast=if racePilot>.5 or droneStationHold>.5 then station[1] else sub.estimate[1],
      stationNorth=if racePilot>.5 or droneStationHold>.5 then station[2] else sub.estimate[2],stationUp=stationUp,motorCut=motorCut,
      raceNavigation=racePilot);
    Real receiverPosition[8,2],receiverWater[8];
    discrete Real sampledWake[8](each start=0,each fixed=true),priorWake[8](each start=0,each fixed=true);
  equation
    sailLandingWrench=drone.sailWrench[7:12];
    committeeLandingWrench=drone.deckWrench[7:12];
    windProbe=drone.position[1:2];
    receiverPosition[1,:]=sub.position[1:2];
    receiverPosition[2:7,:]=sub.propPosition[:,1:2];
    receiverPosition[8,:]=drone.position[1:2];
    for i in 1:8 loop
      receiverWater[i]=(1-boat.waterFraction)*priorWake[i]+boat.waterFraction*sampledWake[i]
        +boat.swellAmplitude*sin(boat.swellPhase+boat.swellK*((receiverPosition[i,1]-boat.east)*cos(boat.swellBearing)
        +(receiverPosition[i,2]-boat.north)*sin(boat.swellBearing)));
    end for;
    when sample(0,.1) then
      for i in 1:8 loop
        sampledWake[i]=RumPakStd.Entities.RegattaBase.localWaveElevation(world.waves.height,world.waves.wakeHeight,receiverPosition[i,:],
          {world.waves.driftE,world.waves.driftN},{boat.east,boat.north},world.waves.period)
          +RumPakStd.Entities.RegattaBase.nearHullElevation(bowSources,bowFrame,bowSpeed,receiverPosition[i,:]);
      end for;
      priorWake=if initial() then sampledWake else pre(sampledWake);
    end when;
  end MultiVehicleSurvey;

  model HobieRace "A local Hobie 16 with shared wind, water and race physics"
    extends Race;
    // Every sampled clock here is a multiple of 0.1 s, so a host may step across the 100 ms water boundary in one call.
    parameter Integer waterBoundaryTicks=10 "The water boundary in 10 ms host ticks";
  equation
    sailLandingWrench=zeros(6);
    committeeLandingWrench=zeros(6);
    windProbe={boat.east,boat.north};
  end HobieRace;

  model SloopRace "A local pilothouse sloop with shared wind, water and race physics"
    extends Race(final hobie=false);
  equation
    sailLandingWrench=zeros(6);
    committeeLandingWrench=zeros(6);
    windProbe={boat.east,boat.north};
  end SloopRace;
end Scenarios;
