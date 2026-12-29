within RumPakStd.Worlds.Ocean;
model Sailboat "A Hobie 16 or pilothouse sloop in the Ocean world: its hull-water sampling, bow wave, wildlife contact and race tactics"
  extends Rumoca.Simulation.Robotics.Body;
  extends Rumoca.Marine.Sailing.Sailboat(seaClockOffset=world.seaClockOffset,
    obstacleWrench=dockWrench+island.wrench,
    contacts(wildlifeLength=if hobie then 5.04 else 2.32,wildlifeHalfWidth=if hobie then .18 else .33,
      wildlifeSpacing=halfSpacing,wildlifeDraft=if hobie then .25 else .28,wildlifeMass=totalMass,
      animals=animals,animalTraffic=animalTraffic,animalJoints=animalJoints),
    catamaran=hobie,
    hobie16=hobie,
    mass=if hobie then 205 else 64,
    // Launch the Hobie near static flotation at the default initial tide (.28766 m).
      launchHeight=if hobie then .45737 else .069,
    ballastMass=if hobie then 60 else 0,
    halfSpacing=if hobie then 1.02 else 0,
    deckZ=if hobie then .23 else .077,
    centerMassX=if hobie then -.28 else -.14846,
    stationX=if hobie then {-2.520,-1.9,-.9,.15,1.12,1.95,2.520} else {-1.1,-.82,-.3,.18,.63,.98,1.22},
    beamHalf=if hobie then {.09,.156,.185,.184,.155,.093,.009} else {.22,.29,.335,.32,.235,.12,.01},
    forestaySlope=if hobie then 1.82/5.1 else 1.04/2.69,
    yawInertia=if hobie then 315 else 19,
    rollInertia=if hobie then 520 else 28,
    pitchInertia=if hobie then 625 else 12,
    foilX=if hobie then {.15,-2.42,.15,-2.42} else {.06,-.93,0,0},
    foilY=if hobie then {1.02,1.02,-1.02,-1.02} else zeros(4),
    foilArea=if hobie then {.62,.11,.62,.11} else {.115,.044,0,0},
    aspect=if hobie then {.65,3.4,.65,3.4} else {3.5,2.6,1,1},
    reachTrial=0,
    windEast=world.wind.localEast,
    windNorth=world.wind.localNorth,
    currentEast=world.boatWater.meanFlow[1],
    currentNorth=world.boatWater.meanFlow[2],
    orbitalEast=world.boatWater.velocity[1]-world.boatWater.meanFlow[1],
    orbitalNorth=world.boatWater.velocity[2]-world.boatWater.meanFlow[2],
    orbitalUp=world.boatWater.velocity[3],
    useSectionWater=1,
    sectionWater=surfaceSections,
    previousWater=priorSections,
    waterStamp=sectionStamp,
    useRefinedSectionWater=hobie,
    refinedSectionWater=hydroSurfaceSamples,
    previousRefinedSectionWater=priorHydroSamples,
    waveHeight=world.boatWater.surface+swimmerWater[13],
    wavePitch=-atan(swimmerWater[14]+world.boatWater.surfaceSlope*{cos(heading),sin(heading)}),
    waveRoll=atan(swimmerWater[15]+world.boatWater.surfaceSlope*{-sin(heading),cos(heading)}),
    swellK=world.swellK,
    swellBearing=world.swellBearing,
    swellOmega=world.swellOmega,
    swellAmplitude=Rumoca.Marine.Environment.SpectralSea.swellHeight(world.seaState),
    wakeEast=world.waves.waveLoad[1],
    wakeNorth=world.waves.waveLoad[2],
    wakeYaw=world.waves.waveLoad[3]);
  outer RumPakStd.Worlds.Ocean.FleetWater world;
  parameter Boolean hobie=true "Choose the hull configuration at translation";
  Rumoca.Simulation.Robotics.ShellPort collider;
  output Real dockWrench[6]=collider.wrench "Contact force and moment in ENU";
  input Real omitWake(start=0) "Leave this hull's wake out of the shared sea";
  input Real finishAllowed=1 "The race lets this boat finish";
  input Real raceMarks[3,2] "Pin end and the two marks of the course, ENU [m]";
  input Real swimmerWater[15](each start=0) "Local swimmer-wave elevations at twelve hull panels, centre elevation, forward and port slopes";
  input Real animalJoints[10,4]=zeros(10,4);
  input Real animalTraffic[10,9](each start=0);
  input Real animals[2,6](each start=0);
  output Real penaltyTarget[2];
  output Real clearingPenalty,penaltyTurning;
  output Real animalWrench[6]=contacts.animalWrench;
  discrete output Real bowProfile[4,25,4](each start=0,each fixed=true);
  discrete output Real bowSources[14,6](each start=0,each fixed=true) "Bound near-hull flow from immersed cross sections";
  discrete output Real bowSpeed[2](each start=0,each fixed=true) "Water-relative boat velocity in the moving frame";
  discrete output Real bowFrame[4](each start=0,each fixed=true) "East, north, cosine and sine of heading, or zeros when disabled";
  discrete output Real surfaceSections[2,6](each start=0,each fixed=true)
    "Tide, background sea, swimmer and peer wakes at each buoyancy strip [m]";
  discrete output Real hydroSurfaceProbes[2,hydroPanelCount,3](each start=0,each fixed=true)
    "East, north and complete elevation of the native hull probes at the sample instant [m]";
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
          +Rumoca.Marine.Environment.elevationAt(wakeGrid,x-driftE,y-driftN,wakePeriod)
          +Rumoca.Marine.Environment.seaHeight(windGrid,x,y)
          +Rumoca.Marine.Sailing.samplePanelWater({swimmer[(hull-1)*6+i] for i in 1:6},stations,nativeX[panel])
          else oldSurface[hull,min(6,panel)];
        probes[hull,panel,:]:={x,y,sampled[hull,panel]+swellAmplitude*sin(x*swellWave[1]+y*swellWave[2]+swellPhase)};
      end for;
    end for;
  end sampleHydroSurface;
protected
  Harbor.PontoonContacts island(final enabled=hobie,halfSpacing=halfSpacing,contactPeriod=contacts.contactPeriod,
    east=east,north=north,heave=heave,heading=heading,rotation=rotation,
    surge=surge,sway=sway,vertical=vertical,spin=spin,rigCollision=rigCollision);
  Real fleetTraffic[10,9],tacticalUpwind;
  discrete Real hydroSurfaceSamples[2,hydroPanelCount](each start=0,each fixed=true);
  discrete Real priorHydroSamples[2,hydroPanelCount](each start=0,each fixed=true);
  discrete Real priorSections[2,6](each start=0,each fixed=true),sectionStamp(start=0,fixed=true);
  Real stripAlong[2,6],stripAcross[2];
  Real hydroAlong[2,hydroPanelCount];
equation
  rendered.pose.r=collider.position;
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(collider.rotation);
  rendered.nLinks=0;
  rendered.linkPose=zeros(rendered.maxLinks,7);
  collider.position={east,north,heave};
  collider.rotation=Rumoca.Marine.Sailing.RigContact.bodyRotation(heading,heel,pitch);
  collider.velocity={ve,vn,vertical};
  collider.spin=Rumoca.Marine.Sailing.RigContact.angularVelocity(heading,pitch,yawRate,rollRate,pitchRate);
  tacticalUpwind=if world.windSpeed>.05 then atan2(-world.wind.localNorth,-world.wind.localEast) else world.windBearing+Modelica.Constants.pi;
  fleetTraffic=cat(1,traffic,sceneTraffic);
  clearingPenalty=noEvent(if hobie and manualHelm<.5 and finishAllowed<.5 and penaltyTurning<.5 then 1 else 0);
  penaltyTarget=Rumoca.Marine.Harbor.Tactics.penaltyEscape({east,north},heading,tacticalUpwind,fleetTraffic,raceMarks);
  penaltyTurning=noEvent(if hobie and manualHelm<.5 and finishAllowed<.5 and
    Rumoca.Marine.Harbor.Tactics.roomToTurn({east,north},fleetTraffic,raceMarks) and
    ({east,north}-Rumoca.Marine.Sailing.Shore.islandCenter)*({east,north}-Rumoca.Marine.Sailing.Shore.islandCenter)>
      (Rumoca.Marine.Harbor.Tactics.islandClearance+12)^2 then 1 else 0);
  for hull in 1:2 loop
    stripAcross[hull]=(3-2*hull)*halfSpacing*cos(heel);
    for panel in 1:6 loop
      stripAlong[hull,panel]=.5*(stationX[panel]+stationX[panel+1])*cos(pitch)
        +(3-2*hull)*halfSpacing*sin(heel)*sin(pitch);
    end for;
    for panel in 1:hydroPanelCount loop
      hydroAlong[hull,panel]=hydroStationGeometry[panel,1]*cos(pitch)
        +(3-2*hull)*halfSpacing*sin(heel)*sin(pitch);
    end for;
  end for;
  when sample(0,.1) then
    bowFrame=if omitWake<.5 then {east,north,cos(heading),sin(heading)} else zeros(4);
    bowSpeed=if omitWake<.5 then
      {bowFrame[3]*(ve-world.waves.currentEast)+bowFrame[4]*(vn-world.waves.currentNorth),
       bowFrame[3]*(vn-world.waves.currentNorth)-bowFrame[4]*(ve-world.waves.currentEast)} else zeros(2);
    if hobie then
      (bowSources,bowProfile)=RumPakStd.Entities.Hobie16.BowWave(bowSpeed,
        Rumoca.Marine.Environment.BowWavePatch.localStrips(world.waves.sourceStrips,bowFrame),
        stationX,beamHalf,-bowFrame[4]*(windEast-ve)+bowFrame[3]*(windNorth-vn));
    else
      bowSources=if omitWake<.5 then Rumoca.Marine.Environment.BowWavePatch.hullSources(
        bowSpeed,Rumoca.Marine.Environment.BowWavePatch.localStrips(world.waves.sourceStrips,bowFrame),stationX,beamHalf) else zeros(14,6);
      bowProfile=zeros(4,25,4);
    end if;
    for hull in 1:2 loop
      for panel in 1:6 loop
        surfaceSections[hull,panel]=swimmerWater[(hull-1)*6+panel]+world.waves.sectionHeight[hull,panel]+world.boatWater.tide+
          Rumoca.Marine.Environment.seaHeight(world.boatWater.tile,
            east+cos(heading)*stripAlong[hull,panel]-sin(heading)*stripAcross[hull],
            north+sin(heading)*stripAlong[hull,panel]+cos(heading)*stripAcross[hull]);
      end for;
    end for;
    (hydroSurfaceSamples,hydroSurfaceProbes)=sampleHydroSurface(
      hydroAlong,stripAcross,east,north,heading,world.waves.driftE,world.waves.driftN,world.waves.period,world.boatWater.tide,
      world.boatWater.tile,world.waves.peerHeight,swimmerWater,surfaceSections,stationX,hydroStationGeometry[:,1],
      world.swellK*{cos(world.swellBearing),sin(world.swellBearing)},-world.swellOmega*(time+world.seaClockOffset),swellAmplitude,hobie);
    priorSections=if initial() then surfaceSections else pre(surfaceSections);
    priorHydroSamples=if initial() then hydroSurfaceSamples else pre(hydroSurfaceSamples);
    sectionStamp=time;
  end when;
end Sailboat;
