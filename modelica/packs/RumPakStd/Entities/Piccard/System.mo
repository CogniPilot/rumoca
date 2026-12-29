within RumPakStd.Entities.Piccard;
model System "Piccard sampling the water at the hull and its six propulsors"
  extends Rumoca.Simulation.Robotics.WindWaterSystem(final nSites=7,body=hull.body,
    spawn(positionENU=Plant.homePosition,heading=0));
  parameter SurveyRoute.Plan surveyPlan=SurveyRoute.localCircuit(spawn.positionENU);
  parameter Real hotelPower(unit="W",min=0)=18;
  input Real manual=1, pilot[4]=zeros(4), manualMode=0, attitudePilot[2]=zeros(2);
  input Real ballastTrim=-1, accessoryPower(unit="W")=0;
  output Boolean powered=plant.floodState[4]>.5;
  output Real pressure=plant.pressure;
  output Real speed=sqrt(plant.velocity*plant.velocity);
  output Real charge=plant.batteryTelemetry[1];
  output Real voltage=plant.batteryTelemetry[2];
  output Real currentDraw=plant.batteryTelemetry[3];
  output Real thrusterRPM=sqrt(sum(plant.propellerRPM.^2)/6)
    "RMS speed of the six independently reversing propeller shafts";
  output Real climbRate=plant.climbRate;
  output Real contact=sqrt(plant.contactForce*plant.contactForce);
protected
  Hull hull(bodyId=bodyId,nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]));
  Plant plant(surveyPlan=surveyPlan,hotelPower=hotelPower,accessoryPower=accessoryPower,
    spawnPosition=spawn.positionENU,spawnHeading=spawn.yawENU,
    mappedCurrent=cat(1,{1},water[1,:]),
    hullSurfaceOffset=surface[1],propSurfaceOffset=surface[2:7],
    windSpeed=sqrt(sum(air[1,:].^2)),windDirection=atan2(air[1,2],air[1,1]+1e-12),
    sensor=zeros(91),navigationUp=0,navigationUpValid=0,elevationRanges=zeros(100),manual=manual,pilot=pilot,
    animalTraffic=zeros(10,9),animalJoints=zeros(10,4),stationCurrent=zeros(6,4),
    scanConstraints=zeros(8,10),peerCruisers=zeros(9,14),peerLiftStates=zeros(9,2),
    flood=0,ballastTrim=ballastTrim,manualMode=manualMode,attitudePilot=attitudePilot);
equation
  connect(plant.shell,hull.frame);
  sites[1,:]=plant.position;
  sites[2:7,:]=plant.propPosition;
  // The plant's orientation is its body (forward, port, up) to ENU quaternion, scalar first;
  // it is integrated, so the rendered pose is its normalized value.
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.normalize(plant.orientation);
end System;
