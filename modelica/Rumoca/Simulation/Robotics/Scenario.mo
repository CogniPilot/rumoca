within Rumoca.Simulation.Robotics;
model Scenario "Place a catalog system in a world"
  replaceable model Environment = Rumoca.Simulation.Robotics.UniformWorld constrainedby Rumoca.Simulation.Robotics.EarthWorld;
  replaceable model PlatformType = Rumoca.Simulation.Robotics.FieldProbe constrainedby Rumoca.Simulation.Robotics.PartialSystem;
  inner Environment world;
  extends SceneryPage(nPlacedObstacles=world.sceneryPageSize);
  PlatformType system(
    nObstacles=world.collision.nBoxes+nPlacedObstacles,
    obstacles=cat(1,world.collision.boxes,placedObstacles));
end Scenario;
