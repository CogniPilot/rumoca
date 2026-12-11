within Rumoca.Simulation;
partial model PartialEnvironment "World fields at the locations requested by a system"
  parameter Integer nSites(min=1)=1;
  input Real sites[nSites,3](each unit="m") "Requested ENU sample locations";
  output Real air[nSites,3](each unit="m/s") "Ambient air velocity";
  output Real water[nSites,3](each unit="m/s") "Ambient water velocity";
  output Real surface[nSites](each unit="m") "Free-surface elevation, equal to terrain where dry";
  output Real terrain[nSites](each unit="m") "Bed or floor elevation";
  parameter Integer nObstacles(min=0)=0 "Static solid boxes the world exposes";
  output Real obstacles[nObstacles,7]=zeros(nObstacles,7)
    "Static solid boxes, one Collision box row each: centre and half extents [m], then yaw about up [rad]";
end PartialEnvironment;
