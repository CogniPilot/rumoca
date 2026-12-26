within RumPakStd.Worlds.PurdueAirport;
model World "Purdue University Airport and its approach terrain"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    final nData=3,
    final altitudeDatum=Layout.elevation,
    redeclare function air = wind,
    redeclare function terrain = ground,
    final nObstacles=size(Layout.buildings,1),
    final obstacles=Layout.buildings);

  parameter Real windENU[3](each unit="m/s")=zeros(3);

  function wind "Uniform wind in the airport's local frame"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v := data[1:3];
  end wind;

  function ground "USGS 3DEP terrain relative to the airport datum"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := Terrain.elevation(r[1],r[2]);
  end ground;

equation
  data=windENU;
  annotation(Documentation(info="<html><p>Ground height uses the same sampled elevation and triangle interpolation as the scenery. Airport terminal, hangar, and tower collision boxes come from the same layout as the meshes. Runway dimensions and endpoints are based on the FAA National Airspace System Resource data.</p>
    <p>Use Flight for a runnable F-16 with landing gear, runway controls and the render table. The catalog placement checks the common aircraft interface. Terrain heights are relative to Layout.elevation. Altitude above mean sea level includes that datum.</p>
    <p>Example pairing for <a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Scenario</a> in the <a href=\"modelica://RumPakStd.Worlds\">worlds guide</a> uses <a href=\"modelica://RumPakStd.Entities.F16.System\">F16.System</a> as PlatformType.</p></html>"));
end World;
