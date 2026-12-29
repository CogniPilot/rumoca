within RumPakStd.Worlds.Ocean;
partial model HarborAtmosphere "Harbor wind, terrain and static jetty shared by flight and marine scenarios"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    site=RumPakStd.EarthSites.ocean,
    nObstacles=size(piles,1)+nSupports+1,obstacles=cat(1,piles,landings[1:nSupports,:],jetty[1:1,:]),
    redeclare function air=localWind,
    collision(final hasTerrainSurface=true,final terrainUsesData=false),
    redeclare function terrainRays=Harbor.bedRanges,
    redeclare function surfaceClear=Harbor.bedClear,
    redeclare function terrainSurface=Harbor.bedSurface,
    redeclare function terrain=bed);
  parameter Boolean committeeAfloat=false "The fleet supplies the moving committee launch and its landing pad";
  final parameter Integer nSupports=if committeeAfloat then 1 else 3;
  final parameter Real piles[8,7]=Harbor.jettyPiles();
  final parameter Real jetty[18,7]=Harbor.jetty(.84,piles);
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
  input Real windSpeed(unit="m/s")=sqrt(weatherWind[1]^2+weatherWind[2]^2);
  input Real windBearing(unit="rad")=if noEvent(windSpeed>1e-9) then atan2(weatherWind[2],weatherWind[1]) else prevailingBearing;
  input Real windProbe[2]=focus[1:2] "Where the wind's second sample is taken, ENU [m]";
  replaceable model Wind = Rumoca.Marine.Environment.MarineWind
    constrainedby Rumoca.Marine.Environment.WindAdvection;
  Wind wind(phaseOffset=seaClockOffset,advectionAnchor=windAnchor,
    meanEast=windSpeed*cos(windBearing),meanNorth=windSpeed*sin(windBearing),
    east=focus[1],north=focus[2],droneEast=windProbe[1],droneNorth=windProbe[2]);
end HarborAtmosphere;
