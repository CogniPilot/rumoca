within Rumoca.Worlds.Ocean;
partial model OceanRace "Shared dynamics for the Hobie, sea, wind and race committee"
  parameter Boolean hobie=true "Choose the hull configuration at translation";
  parameter Real prevailingBearing=atan2(4,10);
  parameter Real swellBearing=Rumoca.Marine.Environment.SpectralSea.swellBearing;
  Real swellK=Rumoca.Marine.Environment.SpectralSea.swellWaveNumber(seaState);
  Real swellOmega=sqrt(Rumoca.Marine.Wreck.g*swellK*tanh(swellK*boatWater.waterDepth));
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
  Real fleetTraffic[10,9],raceMarks[3,2],penaltyTarget[2],upwind;
  Real clearingPenalty,penaltyTurning;
  Real sailLandingWrench[6],committeeLandingWrench[6],windProbe[2];
  input Real swimmerWater[15](each start=0) "Local swimmer-wave elevations at twelve hull panels, centre elevation, forward and port slopes";
  input Real animalJoints[10,4]=zeros(10,4);
  input Real animalTraffic[10,9](each start=0);
  input Real animals[2,6](each start=0);
  discrete Real animalWrench[6](each start=0,each fixed=true);
  Rumoca.Marine.Sailing.Sailboat boat(seaClockOffset=seaClockOffset,catamaran=hobie,hobie16=hobie,droneLoad=sailLandingWrench+race.racerLoad+animalWrench,mass=if hobie then 205 else 64,
    // Launch the Hobie near static flotation at the default initial tide (.28766 m).
    launchHeight=if hobie then .45737 else .069,ballastMass=if hobie then 60 else 0,
    halfSpacing=if hobie then 1.02 else 0,deckZ=if hobie then .23 else .077,
    centerMassX=if hobie then -.28 else -.14846,
    stationX=if hobie then {-2.520,-1.9,-.9,.15,1.12,1.95,2.520} else {-1.1,-.82,-.3,.18,.63,.98,1.22},
    beamHalf=if hobie then {.09,.156,.185,.184,.155,.093,.009} else {.22,.29,.335,.32,.235,.12,.01},
    forestaySlope=if hobie then 1.82/5.1 else 1.04/2.69,
    yawInertia=if hobie then 315 else 19,
    rollInertia=if hobie then 520 else 28,pitchInertia=if hobie then 625 else 12,
    foilX=if hobie then {.15,-2.42,.15,-2.42} else {.06,-.93,0,0},
    foilY=if hobie then {1.02,1.02,-1.02,-1.02} else zeros(4),
    foilArea=if hobie then {.62,.11,.62,.11} else {.115,.044,0,0},
    aspect=if hobie then {.65,3.4,.65,3.4} else {3.5,2.6,1,1},
    raceGoal=cat(1,{1},if clearingPenalty>.5 then penaltyTarget else race.pilotTarget),
    tacticalCourse={penaltyTurning,boat.heading+.64*vmgPenaltySide,1},
    manualHelm=sailingManual,rudderInput=rudder,trimInput=trim,vangInput=vang,downhaulInput=downhaul,outhaulInput=outhaul,
    learnedSailing=learnedSailing,
    sailVortexLattice=sailVortexLattice,mainsheetCommand=mainsheetCommand,jibSheetCommand=jibSheetCommand,
    deckManual=deckManual,jibHalyardInput=jibHalyardInput,mainCarInput=mainCar,jibCarInput=jibCar,jibTrimInput=jibSheet,manualJibAssist=manualJibAssist,reachTrial=0,
    ballastManual=ballastManual,ballastCmdX=ballastX,ballastCmdY=ballastY,traffic=traffic,
    trafficTilt=trafficTilt,sceneTilt=cat(1,npcTilt,[race.launchPose[2],-race.launchPose[3]]),collisionRank=collisionRank,
    trafficRigCapsules=trafficRigCapsules,trafficRigVertices=trafficRigVertices,trafficRigRates=trafficRigRates,
    sceneRigCapsules=sceneRigCapsules,sceneRigVertices=sceneRigVertices,sceneRigRates=sceneRigRates,
    sceneTraffic=cat(1,npcVessels,[1,race.committeeEast,race.committeeNorth,race.deckState[4],race.deckState[7],race.deckState[8],race.deckState[12],race.launchPose[1],3]),
    navigationMarks={{if i<=race.activeBuoys then 1 else 0,race.buoyEast[min(i,race.buoyCapacity)],
      race.buoyNorth[min(i,race.buoyCapacity)],0,0,0,0,0,4} for i in 1:8},
    windEast=wind.localEast,windNorth=wind.localNorth,currentEast=boatWater.meanFlow[1],currentNorth=boatWater.meanFlow[2],
    orbitalEast=boatWater.velocity[1]-boatWater.meanFlow[1],orbitalNorth=boatWater.velocity[2]-boatWater.meanFlow[2],orbitalUp=boatWater.velocity[3],
    useSectionWater=1,sectionWater=surfaceSections,previousWater=priorSections,waterStamp=sectionStamp,
    useRefinedSectionWater=hobie,refinedSectionWater=hydroSurfaceSamples,previousRefinedSectionWater=priorHydroSamples,
    waveHeight=boatWater.surface+swimmerWater[13],wavePitch=-atan(swimmerWater[14]+boatWater.surfaceSlope*{cos(boat.heading),sin(boat.heading)}),
    waveRoll=atan(swimmerWater[15]+boatWater.surfaceSlope*{-sin(boat.heading),cos(boat.heading)}),
    swellK=swellK,swellBearing=swellBearing,swellOmega=swellOmega,swellAmplitude=Rumoca.Marine.Environment.SpectralSea.swellHeight(seaState),
    wakeEast=waves.waveLoad[1],wakeNorth=waves.waveLoad[2],wakeYaw=waves.waveLoad[3]);
  Rumoca.Marine.Environment.MarineWind wind(phaseOffset=seaClockOffset,advectionAnchor=windAnchor,meanEast=windSpeed*cos(windBearing),meanNorth=windSpeed*sin(windBearing),
    east=boat.east,north=boat.north,droneEast=windProbe[1],droneNorth=windProbe[2]);
  inner Rumoca.Marine.Environment.WakeSpectrum waves(sharedDrift=true,separatePeerSurface=true,omitWake=omitWake,peers=peerWake,seaClockOffset=seaClockOffset,east=boat.east,north=boat.north,heading=boat.heading,heel=boat.heel,pitch=boat.pitch,
    stations=boat.stationX,separation=boat.halfSpacing,volume=boat.sectionVolume,beamHalf=boat.beamHalf,
    currentEast=boatWater.profile[1,2],currentNorth=boatWater.profile[1,3],windEast=0,windNorth=0,seaAmplitude=0);
  inner Rumoca.Marine.Wreck.Ocean boatWater(seaClockOffset=seaClockOffset,seaState=seaState,pos={boat.east,boat.north,boat.heave},windSpeed=windSpeed,windDirection=windBearing);
  Rumoca.Marine.Sailing.SharedRegatta race(useFleetCourse=useFleetCourse,fleetBuoys=fleetBuoys,fleetCommittee=fleetCommittee,
    courseBuoyCount=courseBuoyCount,courseLayout=courseLayout,courseLength=courseLength,
    courseRoute=courseRoute,courseFinish=courseFinish,
    mooringWind=windSpeed*{cos(windBearing),sin(windBearing)},mooringCurrent=boatWater.meanFlow[1:2],racerState={1,boat.heading,boat.heel,boat.pitch,boat.heave,boat.ve,boat.vn,boat.yawRate,boat.vertical,boat.rollRate,boat.pitchRate},
    racerBowRig=cat(1,boat.rigContactCapsules[21:22,:],boat.rigContactCapsules[12:13,:]),
    hullStations=boat.stationX,hullWidths=boat.beamHalf,hullOffset=boat.halfSpacing,seaClockOffset=seaClockOffset,swellK=swellK,swellBearing=swellBearing,swellOmega=swellOmega,landingReaction=committeeLandingWrench+{boat.committeeReaction[1],boat.committeeReaction[2],0,0,0,boat.committeeReaction[3]},driftEast=waves.driftE,driftNorth=waves.driftN,
    tide=boatWater.tide,swellHeight=boat.swellAmplitude,windBearing=prevailingBearing,utc=epoch+time,raceStart=raceStart,finishAllowed=finishAllowed,east=boat.east,north=boat.north,
    bowSources=bowSources,bowFrame=bowFrame,bowSpeed=bowSpeed);
  discrete output Real bowSources[14,6](each start=0,each fixed=true) "Bound near-hull flow from immersed cross sections";
  discrete output Real bowSpeed[2](each start=0,each fixed=true) "Water-relative boat velocity in the moving frame";
  discrete output Real bowFrame[4](each start=0,each fixed=true) "East, north, cosine and sine of heading, or zeros when disabled";
  discrete output Real surfaceSections[2,6](each start=0,each fixed=true)
    "Tide, background sea, swimmer and peer wakes at each buoyancy strip [m]";
  discrete output Real hydroSurfaceProbes[2,boat.hydroPanelCount,3](each start=0,each fixed=true)
    "East, north and complete elevation of the native hull probes at the sample instant [m]";
  discrete Real hydroSurfaceSamples[2,boat.hydroPanelCount](each start=0,each fixed=true);
  discrete Real priorHydroSamples[2,boat.hydroPanelCount](each start=0,each fixed=true);
  discrete Real priorSections[2,6](each start=0,each fixed=true),sectionStamp(start=0,fixed=true);
  Real stripAlong[2,6],stripAcross[2];
  Real hydroAlong[2,boat.hydroPanelCount];
  function sampleHydroSurface
    input Real along[:,:],across[2],east,north,heading,driftE,driftN,wakePeriod,tide;
    input Real windGrid[32,32],wakeGrid[64,64],swimmer[15],oldSurface[2,6],stations[7],nativeX[size(along,2)];
    input Real swellWave[2],swellPhase,swellAmplitude;
    input Boolean refine;
    output Real sampled[2,size(along,2)],probes[2,size(along,2),3];
  protected
    Real c,s,x,y;
  algorithm
    c:=cos(heading);s:=sin(heading);
    for hull in 1:2 loop
      for panel in 1:size(along,2) loop
        x:=east+c*along[hull,panel]-s*across[hull];
        y:=north+s*along[hull,panel]+c*across[hull];
        sampled[hull,panel]:=if refine then tide
          +Rumoca.Marine.Sailing.RegattaBase.elevationAt(wakeGrid,x-driftE,y-driftN,wakePeriod)
          +Rumoca.Marine.Wreck.Perception.seaHeight(windGrid,x,y)
          +Rumoca.Marine.Sailing.Sailboat.samplePanelWater({swimmer[(hull-1)*6+i] for i in 1:6},stations,nativeX[panel])
          else oldSurface[hull,min(6,panel)];
        probes[hull,panel,:]:={x,y,sampled[hull,panel]+swellAmplitude*sin(x*swellWave[1]+y*swellWave[2]+swellPhase)};
      end for;
    end for;
  end sampleHydroSurface;
equation
  upwind=if windSpeed>.05 then atan2(-wind.localNorth,-wind.localEast) else windBearing+Modelica.Constants.pi;
  fleetTraffic=cat(1,traffic,boat.sceneTraffic);
  raceMarks=[race.pinEast,race.pinNorth;race.markEast[1],race.markNorth[1];race.markEast[2],race.markNorth[2]];
  clearingPenalty=noEvent(if hobie and sailingManual<.5 and finishAllowed<.5 and penaltyTurning<.5 then 1 else 0);
  penaltyTarget=Rumoca.Worlds.Ocean.Harbor.Tactics.penaltyEscape({boat.east,boat.north},boat.heading,upwind,fleetTraffic,raceMarks);
  penaltyTurning=noEvent(if hobie and sailingManual<.5 and finishAllowed<.5 and
    Rumoca.Worlds.Ocean.Harbor.Tactics.roomToTurn({boat.east,boat.north},fleetTraffic,raceMarks) and
    ({boat.east,boat.north}-Rumoca.Marine.Sailing.Shore.islandCenter)*({boat.east,boat.north}-Rumoca.Marine.Sailing.Shore.islandCenter)>
      (Rumoca.Worlds.Ocean.Harbor.Tactics.islandClearance+12)^2 then 1 else 0);
  when sample(0,.025) then
    animalWrench=WildlifeContact(animals,{boat.east,boat.north,boat.heave,boat.heel,boat.pitch,boat.heading},
      {boat.ve,boat.vn,boat.yawRate},boat.totalMass,if hobie then 5.04 else 2.32,
      if hobie then .18 else .33,boat.halfSpacing,if hobie then .25 else .28,animalTraffic,animalJoints);
  end when;
  for hull in 1:2 loop
    stripAcross[hull]=(3-2*hull)*boat.halfSpacing*cos(boat.heel);
    for panel in 1:6 loop
      stripAlong[hull,panel]=.5*(boat.stationX[panel]+boat.stationX[panel+1])*cos(boat.pitch)
        +(3-2*hull)*boat.halfSpacing*sin(boat.heel)*sin(boat.pitch);
    end for;
    for panel in 1:boat.hydroPanelCount loop
      hydroAlong[hull,panel]=boat.hydroStationGeometry[panel,1]*cos(boat.pitch)
        +(3-2*hull)*boat.halfSpacing*sin(boat.heel)*sin(boat.pitch);
    end for;
  end for;
  when sample(0,.1) then
    bowFrame=if omitWake<.5 then {boat.east,boat.north,cos(boat.heading),sin(boat.heading)} else zeros(4);
    bowSpeed=if omitWake<.5 then
      {bowFrame[3]*(boat.ve-waves.currentEast)+bowFrame[4]*(boat.vn-waves.currentNorth),
       bowFrame[3]*(boat.vn-waves.currentNorth)-bowFrame[4]*(boat.ve-waves.currentEast)} else zeros(2);
    bowSources=if omitWake<.5 then Rumoca.Marine.Environment.BowWavePatch.hullSources(
      bowSpeed,Rumoca.Marine.Environment.BowWavePatch.localStrips(waves.sourceStrips,bowFrame),boat.stationX,boat.beamHalf,separatedStern=hobie) else zeros(14,6);
    for hull in 1:2 loop
      for panel in 1:6 loop
        surfaceSections[hull,panel]=swimmerWater[(hull-1)*6+panel]+waves.sectionHeight[hull,panel]+boatWater.tide+
          Rumoca.Marine.Wreck.Perception.seaHeight(boatWater.tile,
            boat.east+cos(boat.heading)*stripAlong[hull,panel]-sin(boat.heading)*stripAcross[hull],
            boat.north+sin(boat.heading)*stripAlong[hull,panel]+cos(boat.heading)*stripAcross[hull]);
      end for;
    end for;
    (hydroSurfaceSamples,hydroSurfaceProbes)=sampleHydroSurface(
      hydroAlong,stripAcross,boat.east,boat.north,boat.heading,waves.driftE,waves.driftN,waves.period,boatWater.tide,
      boatWater.tile,waves.peerHeight,swimmerWater,surfaceSections,boat.stationX,boat.hydroStationGeometry[:,1],
      swellK*{cos(swellBearing),sin(swellBearing)},-swellOmega*(time+seaClockOffset),boat.swellAmplitude,hobie);
    priorSections=if initial() then surfaceSections else pre(surfaceSections);
    priorHydroSamples=if initial() then hydroSurfaceSamples else pre(hydroSurfaceSamples);
    sectionStamp=time;
  end when;
end OceanRace;
