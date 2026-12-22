within RumPakStd.Worlds.Utility.Empty;
model World "Flat ground, still air, and no scene objects"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    redeclare function air = stillAir,
    redeclare function terrain = ground,
    redeclare function surface = ground,
    final nObstacles = 0);

  function stillAir
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v := zeros(3);
  end stillAir;

  function ground
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := 0;
  end ground;
end World;
