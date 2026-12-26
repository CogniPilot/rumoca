within RumPakStd.Worlds.Ocean;
partial model HarborAtmosphere "Harbor wind, terrain and static jetty shared by flight and marine scenarios"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    nObstacles=size(piles,1)+size(landings,1),obstacles=cat(1,piles,landings),
    redeclare function air=localWind,
    redeclare function terrain=bed);
  final parameter Real piles[8,7]=Harbor.jettyPiles();
  final parameter Real landings[3,7]=Harbor.landingSites();
  function localWind "Local air velocity at the focus of the moving ocean patch"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v:=data[1:3];
  end localWind;
  function bed "Surveyed island and harbor bed"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value:=Rumoca.Marine.Sailing.Shore.seabed(r[1],r[2]);
  end bed;
  parameter Real prevailingBearing=atan2(4,10);
  input Real seaClockOffset=0 "Shared incident sea time minus simulation time [s]";
  input Real windAnchor[5]=zeros(5);
  input Real windSpeed(unit="m/s")=10*1852/3600,windBearing(unit="rad")=prevailingBearing;
  input Real focus[3]=zeros(3) "The point the sea grid and the wind follow, ENU [m]";
  input Real windProbe[2]=focus[1:2] "Where the wind's second sample is taken, ENU [m]";
  replaceable model Wind = Rumoca.Marine.Environment.MarineWind
    constrainedby Rumoca.Marine.Environment.WindAdvection;
  Wind wind(phaseOffset=seaClockOffset,advectionAnchor=windAnchor,
    meanEast=windSpeed*cos(windBearing),meanNorth=windSpeed*sin(windBearing),
    east=focus[1],north=focus[2],droneEast=windProbe[1],droneNorth=windProbe[2]);
end HarborAtmosphere;
