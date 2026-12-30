within RumPakStd.Entities.F16;
model GroundPatchFlight "Start on the selected runway or in flight above a coordinate"
  extends Flight(
    redeclare replaceable model Environment=Rumoca.Simulation.Robotics.GroundPatchWorld,
    world(sceneryPageSize=16,patch=groundPatch),
    final nPlacedObstacles=16,
    startGroundHeight=0,
    startHeight=positionENU[3]+parked*Rig.parkedHeight,
    trimDatum=(1-parked)*0.4697*radiansPerDegree,
    engineCutoffCommand=0,brakeCommand=0,gearCommand=parked,throttle=launchPower,
    aircraft(gearStart=parked,flapStart=parked,
      initialState=Dynamics.launchState({positionENU[1],positionENU[2],startHeight},
        heading,175*(1-parked),incidence,incidence,launchPower,radiansPerDegree)));
  input Real groundPatch[5]=zeros(5);
  final parameter Real parked=if positionENU[3]<=0 then 1 else 0;
  final parameter Real incidence(unit="rad")=0.032*(1-parked);
  final parameter Real launchPower=0.4*(1-parked);
  output Real launchParked=parked;
  output Real launchThrottle=launchPower;
  output Real sceneryRadius(unit="m")=45;
  output Real collisionBuildings[nPlacedObstacles,7]=placedObstacles;
end GroundPatchFlight;
