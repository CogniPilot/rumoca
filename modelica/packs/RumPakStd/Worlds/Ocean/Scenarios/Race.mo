within RumPakStd.Worlds.Ocean.Scenarios;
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
  input Real finishAllowed=1;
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
  RumPakStd.Worlds.Ocean.Sailboat boat(id=0,meshId=if hobie then 7 else 8,fidelity=fidelity,rigidStays=rigidStays,fixedSheets=fixedSheets,rigidMast=rigidMast,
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
  Rumoca.Simulation.Systems.ShellContacts hull(final sites=boat.contactSites,
    final terrainEnabled=not hobie,final meshes=boat.dockHulls,final faces=boat.pontoonContactFaces);
  extends Mission(
    world(localHull=true,separatePeerSurface=true,windProbe=windProbe,
      hullHeading=boat.heading,hullHeel=boat.heel,hullPitch=boat.pitch,
      stations=boat.stationX,hullBeam=boat.beamHalf,hullSeparation=boat.halfSpacing,hullVolume=boat.sectionVolume),
    race(racerState={1,boat.heading,boat.heel,boat.pitch,boat.heave,boat.ve,boat.vn,boat.yawRate,boat.vertical,boat.rollRate,boat.pitchRate},
      bowSites=if hobie then [1.52,1.02,-.31;1.52,-1.02,-.31] else [.64,.36,-.1;.64,-.36,-.1],
      racerBowRig=cat(1,boat.rigContactCapsules[21:22,:],boat.rigContactCapsules[12:13,:]),
      hullStations=boat.stationX,hullWidths=boat.beamHalf,hullOffset=boat.halfSpacing,
      swellHeight=boat.swellAmplitude,finishAllowed=finishAllowed,
      bowSources=boat.bowSources,bowFrame=boat.bowFrame,bowSpeed=boat.bowSpeed));
equation
  connect(boat.rendered,render.entities[1]);
  focus=boat.collider.position;
  committeeLoad=committeeLandingWrench+{boat.committeeReaction[1],boat.committeeReaction[2],0,0,0,boat.committeeReaction[3]};
  connect(boat.collider,hull.frame);
  raceMarks=[race.pinEast,race.pinNorth;race.markEast[1],race.markNorth[1];race.markEast[2],race.markNorth[2]];
end Race;
