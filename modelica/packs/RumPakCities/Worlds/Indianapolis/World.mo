within RumPakCities.Worlds.Indianapolis;
model World "Surveyed downtown terrain and roads"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    redeclare function terrain = road, redeclare function surface = ground);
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
end World;
