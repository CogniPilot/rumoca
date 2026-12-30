within RumPakStd.Worlds.Ocean.Scenarios;
model DroneFlight "RDD2 with marine weather, immersion and landing contact"
  extends Mission(world(collision(
    nPanels=size(islandStructures,1),nCapsules=size(islandTrunks,1),
    panels=islandStructures,capsules=islandTrunks)));
  input Real flightManual(start=1),flightPilot[4],motorCut;
  input Real flightMode(start=0),racePilot(start=0);
  input Real autoLand=0,landingCue[6]=zeros(6),landingRange[2]=zeros(2);
  input Real station[2](start={-5,0});
  input Real stationUp=5 "Autonomous waypoint altitude in ENU metres";
  input Real peerDeck[14] "Active, catamaran flag, then ENU deck state";
  input Real rotorWakeTraffic[4,12]=zeros(4,12),droneTraffic[4,14]=zeros(4,14);
  input Real vesselDecks[4,14]=zeros(4,14) "Nearby surface vessel deck pose and twist";
  input Real islandStructures[320,13]=zeros(320,13),islandTrunks[40,7]=zeros(40,7);
  RumPakStd.Entities.Rdd2.Rdd2Survey drone(id=0,meshId=5,islandPad=RumPakStd.Worlds.Ocean.Harbor.islandPad,
    autoLand=autoLand,landingCue=landingCue,landingRange=landingRange,vesselDecks=vesselDecks,rotorWakeTraffic=rotorWakeTraffic,droneTraffic=droneTraffic,flightMode=flightMode,gpsDropout=0,sailDeckEnabled=peerDeck[1],isCatamaran=peerDeck[2],sailDeckState=peerDeck[3:14],
    movingPanels=world.landing.panels,panelSpeed=world.landing.speed,
    islandStructures=world.collision.panels,islandTrunks=world.collision.capsules,
    deckEnabled=1,deckState=race.deckState,windENU=world.wind.droneWind,currentENU=world.boatWater.velocity,
    waterLevel=world.boatWater.surface+probe.elevation[1],pilot=flightManual,forward=flightPilot[1],
    left=flightPilot[2],climb=flightPilot[3],turn=flightPilot[4],raceNavigation=racePilot,
    stationEast=if racePilot>.5 then race.pilotTarget[1] else station[1],stationNorth=if racePilot>.5 then race.pilotTarget[2] else station[2],stationUp=stationUp,motorCut=motorCut);
  RumPakStd.Worlds.Ocean.SurfaceProbe probe(n=1,position={focus[1:2]});
equation
  connect(drone.rendered,render.entities[1]);
  focus=drone.position;
  committeeLoad=drone.deckWrench[7:12];
end DroneFlight;
