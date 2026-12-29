within RumPakStd.Worlds.Ocean.Scenarios;
model PiccardDive "Submarine with onboard navigation and a shared sea"
  extends Mission;
  input Real imagingSonar(start=0) "Request a sonar ping independently of optical acquisition and mapping";
  input Real idleCamera(start=0),subManual(start=1),subPilot[4],subMode(start=0),subAttitudePilot[2];
  input Real subBallastTrim(start=-1);
  input Real peerCruisers[9,14](each start=0),peerLiftStates[9,2](each start=0);
  input Real animalTraffic[10,9](each start=0),animalJoints[10,4](each start=0);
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
    surveyPlan=RumPakStd.Worlds.Ocean.Harbor.SurveyRoute.plan,id=0,meshId=6,imagingSonar=imagingSonar,idleCamera=idleCamera,mappedCurrent=mappedCurrent,stationCurrent=stationCurrent,animalTraffic=animalTraffic,animalJoints=animalJoints,flood=subFlood,peerCruisers=peerCruisers,peerLiftStates=peerLiftStates,hoist=subHoist,hoistUp=subHoistUp,hoistQuaternion=subHoistQuaternion,
    hoistAngularVelocity=subHoistAngularVelocity,scanConstraints=scanConstraints,seaClockOffset=seaClockOffset,seaState=seaState,windSpeed=windSpeed,windDirection=windBearing,
    manual=subManual,pilot=subPilot,manualMode=subMode,attitudePilot=subAttitudePilot,ballastTrim=subBallastTrim,
    hullSurfaceOffset=receivers.elevation[1],propSurfaceOffset=receivers.elevation[2:7]);
  Real receiverPosition[7,2];
  RumPakStd.Worlds.Ocean.SurfaceProbe receivers(n=7,position=receiverPosition);
equation
  connect(sub.shell,subHull.frame);
  connect(sub.rendered,render.entities[1]);
  focus=sub.position;
  committeeLoad=zeros(6);
  receiverPosition[1,:]=sub.position[1:2];
  receiverPosition[2:7,:]=sub.propPosition[:,1:2];
end PiccardDive;
