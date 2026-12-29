within RumPakStd.Worlds.Ocean.Scenarios;
model SeaRayCruise "2025 Sea Ray Sundancer 320 with twin sterndrives"
  extends Mission(race(bowSites=[1.65,.62,-.46;1.65,-.62,-.46],racerState=boat.racerState,
    hullStations=boat.cruiserStations,hullWidths=2*boat.halfStripBeam),world(localHull=true,hullHeading=boat.boatPose[6],hullHeel=boat.boatPose[4],hullPitch=boat.boatPose[5],
    waves(pressureLoad=boat.planingLift),
    stations=boat.cruiserStations,hullBeam=boat.halfStripBeam,hullSeparation=boat.stripOffset,hullVolume=boat.stripVolume));
  Rumoca.Simulation.Systems.ShellContacts hull(final sites=boat.contactSites);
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
  output Real stripEast[2,6]=boat.stripEast "Buoyancy sample positions for local wave fields [m]";
  output Real stripNorth[2,6]=boat.stripNorth "North coordinates of the same twelve samples [m]";
  output Real stripZ[2,6]=boat.stripZ;
  output Real stripForce[2,6]=boat.stripForce;
  output Real stripVolume[2,6]=boat.stripVolume;
  output Real panelSea[2,6]=boat.panelSea;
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
  RumPakStd.Worlds.Ocean.SeaRay boat(id=0,meshId=4,omitWake=omitWake,raceLoad=race.racerLoad,
    driveMode=driveMode,autoTabs=autoTabs,tabCommand=tabCommand,
    committeeVessel={1,race.committeeEast,race.committeeNorth,race.deckState[4],race.deckState[7],race.deckState[8],race.deckState[12],race.launchPose[1],3},
    committeeTilt={race.launchPose[2],-race.launchPose[3]},
    referenceMass=referenceMass,cruiserStations=cruiserStations,halfStripBeam=halfStripBeam,displacementFraction=displacementFraction,addedHeaveMass=addedHeaveMass,rollInertia=rollInertia,pitchInertia=pitchInertia,initialEast=initialEast,initialNorth=initialNorth,initialHeading=initialHeading,throttleLever=throttleLever,helmLever=helmLever,startEncounter=startEncounter,lowerAnchor=lowerAnchor,wiperSwitch=wiperSwitch,peerSubs=peerSubs,droneLandingLoad=droneLandingLoad,initialHoistLevel=initialHoistLevel,sternLiftGoal=sternLiftGoal,sternLiftOccupied=sternLiftOccupied,liftFormCd=liftFormCd,liftForkExposure=liftForkExposure,bilgePump=bilgePump,encounterTargets=encounterTargets,traffic=traffic,trafficTilt=trafficTilt,npcTilt=npcTilt,npcVessels=npcVessels,swimmerWater=swimmerWater,animalJoints=animalJoints,animalTraffic=animalTraffic,animals=animals,engineOffAfter=engineOffAfter,engineCrankTime=engineCrankTime,shaftRpmAhead=shaftRpmAhead,shaftRpmAstern=shaftRpmAstern);
equation
  connect(boat.rendered,render.entities[1]);
  connect(boat.collider,hull.frame);
  focus=boat.boatPose[1:3]; committeeLoad={boat.committeeReaction[1],boat.committeeReaction[2],0,0,0,boat.committeeReaction[3]};
end SeaRayCruise;
