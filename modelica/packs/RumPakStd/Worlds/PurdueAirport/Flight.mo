within RumPakStd.Worlds.PurdueAirport;
model Flight "F-16 over Purdue University Airport with shared render poses"
  import F16=RumPakStd.Entities.F16;
  extends F16.Flight(
    redeclare model Environment=World,
    final nPlacedObstacles=16,
    heading=Modelica.Constants.pi/2-startHeading,
    final startGroundHeight=Terrain.elevation(startEast,startNorth),
    positionENU={startEast,startNorth,if cloudStart>0.5 then 3200 else startGroundHeight},
    startHeight=positionENU[3]*cloudStart+(1-cloudStart)*(approachStart*(thresholdHeight+thresholdCrossingHeight-startDistance*tan(approachAngle))+
      (1-approachStart)*(positionENU[3]+F16.Rig.parkedHeight)),
    throttle=0.125*approachStart+0.55*cloudStart,
    engineCutoffCommand=0,brakeCommand=0,
    grassContact={Terrain.grassFraction(aircraft.wheelContactPosition[i,:]) for i in 1:3},
    aircraft(
      gearStart=1-cloudStart,flapStart=1-cloudStart,
      initialState=F16.Dynamics.launchState({positionENU[1],positionENU[2],Layout.elevation+startHeight},
        heading,startAirspeed,0.08*approachStart+0.04*cloudStart,
        (0.08-approachAngle)*approachStart+0.04*cloudStart,
        0.125*approachStart+0.55*cloudStart,F16.radiansPerDegree)));

  parameter Real approachStart(min=0,max=1)=0 "Begin on the Runway 10 final approach";
  parameter Real cloudStart(min=0,max=1)=0 "Start airborne at the selected ENU height, clean configuration";
  final parameter Real thresholdHeight(unit="m")=Terrain.elevation(Layout.runways[1,1],Layout.runways[1,2]);
  final parameter Real approachAngle(unit="rad")=3*F16.radiansPerDegree;
  final parameter Real thresholdCrossingHeight(unit="m")=53*F16.metresPerFoot;
  parameter Real startDistance(unit="m")=25-max(approachStart,cloudStart)*(25+3*1852) "Distance from the runway 10 threshold";
  parameter Real startHeading(unit="rad")=Layout.runways[1,3] "ENU heading";
  parameter Real startEast(unit="m")=Layout.runways[1,1]+startDistance*cos(startHeading);
  parameter Real startNorth(unit="m")=Layout.runways[1,2]+startDistance*sin(startHeading);
  parameter Real rolloutAirspeed(unit="m/s")=0 "Initial airspeed for a runway roll";
  parameter Real cloudAirspeed(unit="m/s")=190 "Initial true airspeed for the high-altitude start";
  final parameter Real startAirspeed(unit="m/s")=cloudAirspeed*cloudStart+(1-cloudStart)*(116*approachStart+(1-approachStart)*rolloutAirspeed);
  input Real towerRequest=0 "Contact the simulated tower";
  output Real localizer(unit="1")=ils.localizer;
  output Real glideSlope(unit="1")=ils.glideSlope;
  output Real localizerVisible(unit="1")=ils.localizerVisible;
  output Real glideSlopeVisible(unit="1")=ils.glideSlopeVisible;
  output Real runwayDistance(unit="m")=ils.distance;
  output Real launchParked=if startAirspeed>0 then 0 else 1;
  output Real launchThrottle(unit="1")=0.125*approachStart+0.55*cloudStart;
  output Real towerCall=tower.call;
  output Real towerTransmission=tower.transmission;
  output Real collisionBuildings[size(Layout.buildings,1)+nPlacedObstacles,7]=aircraft.obstacles;
protected
  Rumoca.Avionics.InstrumentLanding ils(
    threshold={Layout.runways[1,1],Layout.runways[1,2],thresholdHeight},heading=Layout.runways[1,3],
    localizerDistance=Layout.runways[1,4]+300,glideAngle=approachAngle,crossingHeight=thresholdCrossingHeight,
    position=aircraft.positionENU);
  Tower tower(request=towerRequest,localizerVisible=localizerVisible,glideSlopeVisible=glideSlopeVisible,
    distance=runwayDistance,wheelLoad=wheelLoad);
  annotation(experiment(StopTime=15,Interval=0.02));
end Flight;
