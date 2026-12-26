within RumPakStd.Worlds.Empty;
model World "Flat ground, still air, and no scene objects"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    redeclare function air = stillAir,
    redeclare function terrain = ground,
    redeclare function surface = ground,
    final nObstacles = 0);

  function stillAir = Rumoca.Simulation.Core.Fields.Still;

  function ground
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := 0;
  end ground;
  annotation(Documentation(info="<html><p>Begin here to check command direction, coordinates and pose publication. Air velocity and ground elevation are zero. There are no static obstacles. DefenderDrive publishes a root pose and six link rows.</p>
    <p>Example pairing for <a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Scenario</a> in the <a href=\"modelica://RumPakStd.Worlds\">worlds guide</a> uses <a href=\"modelica://RumPakStd.Entities.Defender110.System\">Defender110.System</a> as PlatformType.</p></html>"));
end World;
