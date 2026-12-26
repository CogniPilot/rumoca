within RumPakStd.Worlds.McAllisterPark;
model World "McAllister Park terrain and the Wabash River"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    nData=6,
    redeclare function air = wind,
    redeclare function terrain = bed,
    redeclare function surface = level,
    redeclare function water = river);
  parameter Real windENU[3](each unit="m/s")=zeros(3) "Uniform ambient wind";
  function wind "The uniform ambient wind"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v := data[1:3];
  end wind;
  parameter Real currentENU[3](each unit="m/s")=zeros(3) "Prescribed river current";
  function channel "Bed and water level at a point: the survey, carved where the channel runs"
    input Real east, north;
    output Real terrain, surface, bankDistance "Positive inside the mapped channel";
  protected
    Real ground, level, bedWeight, depthWeight;
  algorithm
    ground := surveyHeight(east, north);
    (bankDistance, level) := riverSection(east, north);
    bedWeight := min(1, max(0, (bankDistance + 6)/3.5));
    depthWeight := min(1, max(0, bankDistance/23));
    terrain := ground + bedWeight^2*(3 - 2*bedWeight)*
      min(0, level - 0.10 - 3.45*depthWeight^2*(3 - 2*depthWeight) - ground);
    surface := if bankDistance >= 0 then max(terrain, level) else terrain;
  end channel;
  function bed
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    (value) := channel(r[1], r[2]);
  end bed;
  function level
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    (, value) := channel(r[1], r[2]);
  end level;
  function river "The prescribed current inside the channel, between bed and surface; still water elsewhere"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  protected
    Real terrain, surface, bankDistance;
  algorithm
    (terrain, surface, bankDistance) := channel(r[1], r[2]);
    v := if bankDistance >= 0 and r[3] >= terrain and r[3] <= surface then data[4:6] else zeros(3);
  end river;
equation
  data=cat(1, windENU, currentENU);
  annotation(Documentation(info="<html><p>ENU coordinates in metres. The 5 m USGS 3DEP survey is clamped at its boundary. Wabash water levels follow the smoothed DEM channel centre. The submerged bed is illustrative. Set currentENU and windENU for the experiment.</p>
    <p>An aircraft reads wind and terrain. For a submerged platform use bed elevation and surface level separately. The water field applies the prescribed current only inside the channel.</p>
    <p>Example pairing for <a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Scenario</a> in the <a href=\"modelica://RumPakStd.Worlds\">worlds guide</a> uses <a href=\"modelica://RumPakStd.Entities.Cubs2.System\">Cubs2.System</a> as PlatformType.</p></html>"));
end World;
