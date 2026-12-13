within Rumoca.Tests;
model WorldObstacleContractTests "A world that declares no solids exposes none, and a system placed in it receives none"
  extends Rumoca.Simulation.Robotics.Scenario;
equation
  assert(world.nObstacles == 0 and size(world.obstacles, 1) == 0, "The partial world defaults to no static solids");
  assert(system.nObstacles == 0 and size(system.obstacles, 1) == 0, "The scenario passes the world's solids to the system");
end WorldObstacleContractTests;
