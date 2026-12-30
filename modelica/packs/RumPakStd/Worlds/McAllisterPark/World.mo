within RumPakStd.Worlds.McAllisterPark;
model World "McAllister Park terrain and the Wabash River"
  extends Rumoca.Simulation.Robotics.LandWorld(
    site=RumPakStd.EarthSites.park,
    nData=6,
    redeclare function terrain = bed,
    collision(final hasTerrainBatch=true),
    redeclare function terrainSamples=heights,
    redeclare function surface = level,
    redeclare function water = river);
  parameter Real currentENU[3](each unit="m/s")=zeros(3) "Prescribed river current";
  function channel "Carve the surveyed bed inside the mapped river channel"
    input Real east, north, ground;
    output Real terrain, surface, bankDistance "Positive inside the mapped channel";
  protected
    Real level, bedWeight, depthWeight;
  algorithm
    (bankDistance, level) := riverSection(east, north);
    bedWeight := min(1, max(0, (bankDistance + 6)/3.5));
    depthWeight := min(1, max(0, bankDistance/23));
    terrain := ground + bedWeight^2*(3 - 2*bedWeight)*
      min(0, level - 0.10 - 3.45*depthWeight^2*(3 - 2*depthWeight) - ground);
    surface := if bankDistance >= 0 then max(terrain, level) else terrain;
  end channel;
  function heights "Evaluate the bare-earth grid once for all terrain probes"
    extends Rumoca.Simulation.Core.Fields.ScalarSamples;
  protected
    Real ground[size(points,1)];
  algorithm
    ground:=surveyHeights(points);
    for i in 1:size(points,1) loop
      (values[i]):=channel(points[i,1],points[i,2],ground[i]);
    end for;
  end heights;
  function bed
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    (value) := channel(r[1], r[2], surveyHeight(r[1],r[2]));
  end bed;
  function level
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    (, value) := channel(r[1], r[2], surveyHeight(r[1],r[2]));
  end level;
  function river "The prescribed current inside the channel, between bed and surface; still water elsewhere"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  protected
    Real terrain, surface, bankDistance;
  algorithm
    (terrain, surface, bankDistance) := channel(r[1], r[2], surveyHeight(r[1],r[2]));
    v := if bankDistance >= 0 and r[3] >= terrain and r[3] <= surface then data[4:6] else zeros(3);
  end river;
equation
  data[4:6]=currentENU;
  annotation(Documentation(info="<html><p>ENU coordinates in metres. The 5 m USGS 3DEP survey is clamped at its boundary. Wabash water levels follow the smoothed DEM channel centre. The submerged bed is illustrative. Set currentENU and windENU for the experiment.</p>
    <p>An aircraft reads wind and terrain. For a submerged platform use bed elevation and surface level separately. The water field applies the prescribed current only inside the channel.</p>
    <p>Example pairing for <a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Scenario</a> in the <a href=\"modelica://RumPakStd.Worlds\">worlds guide</a> uses <a href=\"modelica://RumPakStd.Entities.Cubs2.System\">Cubs2.System</a> as PlatformType.</p></html>"));
end World;
