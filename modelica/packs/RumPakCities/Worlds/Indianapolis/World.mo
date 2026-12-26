within RumPakCities.Worlds.Indianapolis;
model World "Surveyed downtown terrain and roads"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    final sceneryPageSize=64,
    redeclare function air = Rumoca.Simulation.Core.Fields.Still,
    redeclare function terrain = road,
    redeclare function surface = ground);
  function road
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := Terrain.roadElevation(r);
  end road;
  function ground
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := Terrain.elevation(r[1],r[2]);
  end ground;
  annotation(Documentation(info="<html><p>The air is still. Wheel contact uses the road elevation through terrain. The separate surface field returns surveyed ground. When checking a crossing, compare the wheel sites with Terrain.roadElevation at the same ENU position.</p>
    <p>Example pairing for <a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Scenario</a> in the <a href=\"modelica://RumPakStd.Worlds\">worlds guide</a> uses <a href=\"modelica://RumPakStd.Entities.Defender110.System\">Defender110.System</a> as PlatformType.</p></html>"));
end World;
