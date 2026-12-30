within RumPakStd.Worlds.Ocean.Scenarios;
model MultiVehicleSurvey "Sailboat, Piccard and RDD2 sharing one ocean, contact reactions and survey clock"
  extends Race(final nVehicles=3,world(collision(
    nPanels=size(islandStructures,1),nCapsules=size(islandTrunks,1),
    panels=islandStructures,capsules=islandTrunks)));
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
  RumPakStd.Entities.Piccard.Hull subHull(bodyId=sub.id);
  RumPakStd.Entities.Piccard.SurveyVehicle sub(
    redeclare function beamRange=RumPakStd.Worlds.Ocean.Harbor.WreckSolids.beamRange,
    surveyPlan=RumPakStd.Worlds.Ocean.Harbor.SurveyRoute.plan,id=nextId,meshId=6,imagingSonar=imagingSonar,idleCamera=idleCamera,mappedCurrent=mappedCurrent,stationCurrent=stationCurrent,animalTraffic=animalTraffic,animalJoints=animalJoints,flood=subFlood,peerCruisers=peerCruisers,peerLiftStates=peerLiftStates,hoist=subHoist,hoistUp=subHoistUp,hoistQuaternion=subHoistQuaternion,
    hoistAngularVelocity=subHoistAngularVelocity,scanConstraints=scanConstraints,seaClockOffset=seaClockOffset,seaState=seaState,windSpeed=windSpeed,windDirection=windBearing,
    manual=subManual,pilot=subPilot,manualMode=subMode,attitudePilot=subAttitudePilot,ballastTrim=subBallastTrim,hullSurfaceOffset=receiverWater[1],propSurfaceOffset=receiverWater[2:7]);
  Rumoca.Marine.Environment.HarborWater droneWater(seaClockOffset=seaClockOffset,seaState=seaState,pos=drone.position,windSpeed=windSpeed,windDirection=windBearing);
  input Real rotorWakeTraffic[4,12]=zeros(4,12),droneTraffic[4,14]=zeros(4,14);
  input Real vesselDecks[4,14]=zeros(4,14) "Nearby surface vessel deck pose and twist";
  RumPakStd.Entities.Rdd2.Rdd2Survey drone(id=nextId+1,meshId=5,islandPad=RumPakStd.Worlds.Ocean.Harbor.islandPad,
    autoLand=autoLand,landingCue=landingCue,landingRange=landingRange,vesselDecks=vesselDecks,rotorWakeTraffic=rotorWakeTraffic,droneTraffic=droneTraffic,flightMode=flightMode,gpsDropout=0,sailDeckEnabled=1,sailDeckState=boat.landingDeck,isCatamaran=if hobie then 1 else 0,deckEnabled=1,deckState=race.deckState,windENU=world.wind.droneWind,currentENU=droneWater.velocity,waterLevel=droneWater.surface+receiverWater[8],
    movingPanels=world.landing.panels,panelSpeed=world.landing.speed,
    islandStructures=world.collision.panels,islandTrunks=world.collision.capsules,
    pilot=flightManual,forward=flightPilot[1],left=flightPilot[2],climb=flightPilot[3],turn=flightPilot[4],
    stationEast=if racePilot>.5 or droneStationHold>.5 then station[1] else sub.estimate[1],
    stationNorth=if racePilot>.5 or droneStationHold>.5 then station[2] else sub.estimate[2],stationUp=stationUp,motorCut=motorCut,
    raceNavigation=racePilot);
  Real receiverPosition[8,2],receiverWater[8];
  discrete Real sampledWake[8](each start=0,each fixed=true),priorWake[8](each start=0,each fixed=true);
equation
  connect(sub.shell,subHull.frame);
  connect(sub.rendered,render.entities[2]);
  connect(drone.rendered,render.entities[3]);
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
      sampledWake[i]=Rumoca.Marine.Environment.localWaveElevation(world.waves.height,world.waves.wakeHeight,receiverPosition[i,:],
        {world.waves.driftE,world.waves.driftN},{boat.east,boat.north},world.waves.period)
        +Rumoca.Marine.Environment.nearHullElevation(bowSources,bowFrame,bowSpeed,receiverPosition[i,:]);
    end for;
    priorWake=if initial() then sampledWake else pre(sampledWake);
  end when;
end MultiVehicleSurvey;
