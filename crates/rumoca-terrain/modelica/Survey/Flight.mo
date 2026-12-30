within RumPakCities.Worlds.Survey;
model Flight "Airborne F-16 at a catalog placement in the same surveyed ENU frame"
  import F16=RumPakStd.Entities.F16;
  extends F16.Flight(
    redeclare model Environment=World,
    world(sceneryPageSize=16),
    final nPlacedObstacles=16,
    startGroundHeight=World.ground(positionENU,0,zeros(3)),
    startHeight=positionENU[3],
    trimDatum=0.4697*F16.radiansPerDegree,
    engineCutoffCommand=0,brakeCommand=0,gearCommand=0,throttle=launchPower,
    aircraft(gearStart=0,flapStart=0,
      initialState=F16.Dynamics.launchState(positionENU,heading,speed,incidence,
        incidence,launchPower,F16.radiansPerDegree)));
  parameter Real speed(unit="m/s")=175;
  parameter Real incidence(unit="rad")=0.032;
  parameter Real launchPower=0.40;
  output Real launchParked=0;
  output Real launchThrottle=launchPower;
  output Real sceneryRadius(unit="m")=45;
  output Real collisionBuildings[nPlacedObstacles,7]=placedObstacles;
end Flight;
