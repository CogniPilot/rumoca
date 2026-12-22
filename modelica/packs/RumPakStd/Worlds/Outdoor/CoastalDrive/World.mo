within RumPakStd.Worlds.Outdoor.CoastalDrive;
model World "Coastal ground with a persistent downtown collision footprint"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    redeclare function terrain=ground,
    redeclare function surface=ground,
    final nObstacles=4,
    final obstacles=RumPakStd.Worlds.Outdoor.City.Layout.blocks);
  RumPakStd.Systems.TrafficLights signals "Traffic signals for the downtown junction";
  function ground
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := Layout.elevation(r[1],r[2]);
  end ground;
end World;
