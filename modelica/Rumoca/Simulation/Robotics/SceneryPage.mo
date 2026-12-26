within Rumoca.Simulation.Robotics;
partial model SceneryPage "Window into spatially indexed fixed scenery"
  parameter Integer nPlacedObstacles(min=0)=0 "Simultaneous nearby boxes";
  input Real placedObstacles[nPlacedObstacles,7]=zeros(nPlacedObstacles,7)
    "ENU center and half extents in meters, yaw in radians. Zero extents disable a row.";
end SceneryPage;
