within Rumoca.Worlds.Ocean;
model World "Single-clock marine world, with onboard perception and guidance"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    nData=nHead+nTile*nTile+nWave*nWave,
    redeclare function air = meanWind,
    redeclare function terrain = bed,
    redeclare function surface = seaSurface,
    redeclare function water = seaCurrent);
  constant Integer nTile=32 "Sea tile size (Rumoca.Marine.Wreck.Perception)";
  constant Integer nWave=Rumoca.Marine.Environment.WakeSpectrum.n "Wave grid size";
  constant Integer nHead=9 "Entries of data before the sea tile";
  function meanWind
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v := {data[1], data[2], 0};
  end meanWind;
  function bed
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := Rumoca.Marine.Harbor.Bathymetry.plane(r[1], r[2]);
  end bed;
  function seaSurface "Tide, the background sea tile and the wind-wave field, at a point"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  protected
    constant Integer n=32, m=Rumoca.Marine.Environment.WakeSpectrum.n, h=9;
  algorithm
    value := data[3]
      + Rumoca.Marine.Wreck.Perception.seaHeight({{data[h+(i-1)*n+j] for j in 1:n} for i in 1:n}, r[1], r[2])
      + Rumoca.Marine.Environment.elevationAt({{data[h+n*n+(i-1)*m+j] for j in 1:m} for i in 1:m},
          r[1]-data[7], r[2]-data[8], data[9]);
  end seaSurface;
  function seaCurrent "Tidal, wind-driven and residual current at a point, sheltered by the coast"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  protected
    constant Real profile[:,3]=Rumoca.Marine.Environment.Current.profile "The water column's (default) residual profile";
    Real residual[2];
  algorithm
    for axis in 1:2 loop
      residual[axis] := Modelica.Math.Vectors.interpolate(profile[:,1], profile[:,axis+1],
        min(max(-r[3], profile[1,1]), profile[size(profile,1),1]));
    end for;
    v := Rumoca.Marine.Environment.Current.meanVelocity(r[3], data[3], data[4], data[5], data[6], residual,
      Rumoca.Marine.Environment.Current.shelterAt(r));
  end seaCurrent;
  parameter Boolean hobie=true "Choose the hull configuration at translation";
  parameter Real prevailingBearing=atan2(4,10);
  input Real windSpeed(start=11)=11,windBearing(start=prevailingBearing)=prevailingBearing,seaState=0,epoch=0;
  input Real sailingManual(start=1)=1,rudder=0,trim=0,vang(start=.5)=.5,downhaul(start=0)=0,deckManual=0,mainCar=0,jibCar=0,jibSheet=0;
  input Real ballastManual=0,ballastX=0,ballastY=0,traffic[4,9]=zeros(4,9);
  input Real subManual(start=1)=1,subPilot[4]=zeros(4),navigationUp(start=0)=0,navigationUpValid(start=0)=0,flightManual(start=1)=1,flightPilot[4]=zeros(4),motorCut=0;
  Rumoca.Marine.Sailing.Sailboat boat(catamaran=hobie,mass=if hobie then 205 else 64,
    launchHeight=if hobie then .2 else .069,ballastMass=if hobie then 60 else 0,
    halfSpacing=if hobie then 1.02 else 0,deckZ=if hobie then .23 else .077,
    centerMassX=if hobie then -.28 else -.14846,
    stationX=if hobie then {-2.555,-1.9,-.9,.15,1.12,1.95,2.555} else {-1.1,-.82,-.3,.18,.63,.98,1.22},
    beamHalf=if hobie then {.09,.156,.185,.184,.155,.093,.009} else {.22,.29,.335,.32,.235,.12,.01},
    spans=if hobie then {7.15,4.56} else {2.6,2.12},feet=if hobie then {2.78,1.98} else {1.28,.60},
    forestaySlope=if hobie then 1.82/5.1 else 1.04/2.69,
    footX=if hobie then {.44,2.26} else {.12,1.16-.10*1.04/2.69},
    footZ=if hobie then {.97,.75} else {.19,.19},yawInertia=if hobie then 315 else 19,
    rollInertia=if hobie then 187 else 28,pitchInertia=if hobie then 292 else 12,
    foilX=if hobie then {.15,-2.42,.15,-2.42} else {.06,-.93,0,0},
    foilY=if hobie then {1.02,1.02,-1.02,-1.02} else zeros(4),
    foilArea=if hobie then {.62,.11,.62,.11} else {.115,.044,0,0},
    aspect=if hobie then {.65,3.4,.65,3.4} else {3.5,2.6,1,1},
    manualHelm=sailingManual,rudderInput=rudder,trimInput=trim,vangInput=vang,downhaulInput=downhaul,
    deckManual=deckManual,mainCarInput=mainCar,jibCarInput=jibCar,jibTrimInput=jibSheet,reachTrial=0,
    ballastManual=ballastManual,ballastCmdX=ballastX,ballastCmdY=ballastY,traffic=traffic,
    // The committee launch is the last scene-traffic slot; the boat computes its contact (no separate committeeLoad).
    sceneTraffic=cat(1,zeros(5,9),[1,race.committeeEast,race.committeeNorth,race.deckState[4],race.deckState[7],race.deckState[8],race.deckState[12],race.launchPose[1],3]),
    sceneTilt=cat(1,zeros(5,2),[race.launchPose[2],-race.launchPose[3]]),
    droneLoad=zeros(6),raceGoal=zeros(3),outhaulInput=.65,manualJibAssist=1,
    refinedSectionWater=zeros(2,boat.hydroPanelCount),previousRefinedSectionWater=zeros(2,boat.hydroPanelCount),
    windEast=wind.localEast,windNorth=wind.localNorth,currentEast=boatWater.meanFlow[1],currentNorth=boatWater.meanFlow[2],
    orbitalEast=boatWater.velocity[1]-boatWater.meanFlow[1],orbitalNorth=boatWater.velocity[2]-boatWater.meanFlow[2],orbitalUp=boatWater.velocity[3],
    useSectionWater=1,sectionWater=surfaceSections,previousWater=priorSections,waterStamp=sectionStamp,
    waveHeight=waves.incident[1]+boatWater.surface,wavePitch=waves.incident[2],waveRoll=waves.incident[3],
    swellAmplitude=.3*seaState,wakeEast=waves.waveLoad[1],wakeNorth=waves.waveLoad[2],wakeYaw=waves.waveLoad[3]);
  Rumoca.Marine.Environment.MarineWind wind(meanEast=windSpeed*cos(windBearing),meanNorth=windSpeed*sin(windBearing),
    east=boat.east,north=boat.north,droneEast=drone.position[1],droneNorth=drone.position[2]);
  Rumoca.Marine.Environment.WakeSpectrum waves(east=boat.east,north=boat.north,heading=boat.heading,heel=boat.heel,pitch=boat.pitch,
    stations=boat.stationX,separation=boat.halfSpacing,volume=boat.sectionVolume,beamHalf=boat.beamHalf,
    currentEast=boatWater.meanFlow[1],currentNorth=boatWater.meanFlow[2],windEast=wind.meanEast,windNorth=wind.meanNorth,seaAmplitude=seaState);
  Rumoca.Marine.Environment.WaterColumn boatWater(pos={boat.east,boat.north,boat.heave},windSpeed=windSpeed,windDirection=windBearing);
  Rumoca.Marine.Sailing.Regatta race(landingReaction=drone.deckWrench[7:12],racerState={1,boat.heading,boat.heel,boat.pitch,boat.heave,boat.ve,boat.vn,boat.yawRate,boat.vertical,boat.rollRate,boat.pitchRate},
    hullStations=boat.stationX,hullWidths=boat.beamHalf,hullOffset=boat.halfSpacing,mooringCurrent=boatWater.meanFlow[1:2],mooringWind={wind.meanEast,wind.meanNorth},wakeTile=waves.height,backgroundTile=boatWater.tile,driftEast=waves.driftE,driftNorth=waves.driftN,
    tide=boatWater.tide,swellHeight=boat.swellAmplitude,windBearing=prevailingBearing,utc=epoch+time,east=boat.east,north=boat.north);
  Rumoca.Systems.Submarine.Piccard.Plant sub(
    // Inputs of the newer Piccard plant this world does not drive: neutral values.
    animalTraffic=zeros(10,9),animalJoints=zeros(10,4),mappedCurrent=zeros(4),stationCurrent=zeros(6,4),scanConstraints=zeros(8,10),
    peerCruisers=zeros(9,14),peerLiftStates=zeros(9,2),flood=0,ballastTrim=0,manualMode=0,attitudePilot=zeros(2),
    windSpeed=windSpeed,windDirection=windBearing,sensor=sensor,elevationRanges=elev,
    manual=subManual,pilot=subPilot,navigationUp=navigationUp,navigationUpValid=navigationUpValid,hullSurfaceOffset=receiverWater[1],propSurfaceOffset=receiverWater[2:7]);
  Rumoca.Marine.Environment.WaterColumn droneWater(pos=drone.position,windSpeed=windSpeed,windDirection=windBearing);
  Rumoca.Systems.Multirotor.Rdd2.Rdd2Survey drone(sailDeckEnabled=0,sailDeckState=zeros(12),isCatamaran=0,flightMode=0,gpsDropout=0,
    deckEnabled=1,deckState=race.deckState,windENU=wind.droneWind,currentENU=droneWater.velocity,waterLevel=droneWater.surface+receiverWater[8],
    pilot=flightManual,forward=flightPilot[1],left=flightPilot[2],climb=flightPilot[3],turn=flightPilot[4],
    stationEast=estimate[1],stationNorth=estimate[2],motorCut=motorCut);
  final parameter Real beams[1017,3]=Rumoca.Marine.Wreck.Perception.directions();
  discrete output Real sensor[91](each start=0,each fixed=true),elev[100](each start=0,each fixed=true),
    image[864](each start=0,each fixed=true),estimate[21](each start=0,each fixed=true),
    keyframes[48,180](each start=0,each fixed=true),features[24,5](each start=0,each fixed=true);
  discrete output Real surfaceSections[2,6](each start=0,each fixed=true)
    "Tide, background sea, local wind waves and hull wake at each buoyancy strip [m]";
  discrete Real priorSections[2,6](each start=0,each fixed=true),sectionStamp(start=0,fixed=true);
  Real stripAlong[2,6],stripAcross[2];
  Real receiverPosition[8,2],receiverWater[8];
  discrete Real sampledWake[8](each start=0,each fixed=true),priorWake[8](each start=0,each fixed=true);
equation
  // data: mean wind (1-2), tide, wind, bearing, tidal east (3-6), wave drift and period (7-9),
  // then the sea tile and the wave grid, each row by row.
  data=cat(1,{wind.meanEast,wind.meanNorth,boatWater.tide,boatWater.wind,boatWater.bearing,boatWater.tidalEast,
    waves.driftE,waves.driftN,waves.period},
    {boatWater.tile[div(k-1,nTile)+1,mod(k-1,nTile)+1] for k in 1:nTile*nTile},
    {waves.height[div(k-1,nWave)+1,mod(k-1,nWave)+1] for k in 1:nWave*nWave});
  receiverPosition[1,:]=sub.position[1:2];
  receiverPosition[2:7,:]=sub.propPosition[:,1:2];
  receiverPosition[8,:]=drone.position[1:2];
  for i in 1:8 loop
    receiverWater[i]=(1-boat.waterFraction)*priorWake[i]+boat.waterFraction*sampledWake[i]
      +boat.swellAmplitude*sin(boat.swellPhase+boat.swellK*((receiverPosition[i,1]-boat.east)*cos(boat.swellBearing)
      +(receiverPosition[i,2]-boat.north)*sin(boat.swellBearing)));
  end for;
  for hull in 1:2 loop
    stripAcross[hull]=(3-2*hull)*boat.halfSpacing*cos(boat.heel);
    for panel in 1:6 loop
      stripAlong[hull,panel]=.5*(boat.stationX[panel]+boat.stationX[panel+1])*cos(boat.pitch)
        +(3-2*hull)*boat.halfSpacing*sin(boat.heel)*sin(boat.pitch);
    end for;
  end for;
  when sample(0,.1) then
    for i in 1:8 loop
      sampledWake[i]=Rumoca.Marine.Environment.elevationAt(waves.height,receiverPosition[i,1]-waves.driftE,
        receiverPosition[i,2]-waves.driftN,waves.period);
    end for;
    priorWake=if initial() then sampledWake else pre(sampledWake);
    // One array assignment, so the sampled block is the single producer of the whole array.
    surfaceSections={{waves.sectionHeight[hull,panel]+boatWater.tide+
      Rumoca.Marine.Wreck.Perception.seaHeight(boatWater.tile,
        boat.east+cos(boat.heading)*stripAlong[hull,panel]-sin(boat.heading)*stripAcross[hull],
        boat.north+sin(boat.heading)*stripAlong[hull,panel]+cos(boat.heading)*stripAcross[hull])
      for panel in 1:6} for hull in 1:2};
    priorSections=if initial() then surfaceSections else pre(surfaceSections);
    sectionStamp=time;
  end when;
  when sample(0,.2) then
    (sensor,elev,image,estimate,keyframes,features)=Rumoca.Marine.Wreck.Perception.sampleFrame(time,
      cat(1,sub.position,sub.orientation,sub.velocity,{sub.yawRate,sub.pressure},sub.specificForce,sub.rates),
      beams,zeros(1017),0,pre(image),pre(estimate),pre(keyframes));
  end when;
end World;
