within Rumoca.Simulation;
partial model PartialSystem "World-facing interface of a catalog system"
  parameter Integer nSites(min=1)=1 "Number of sites requested by this platform";
  output Real sites[nSites,3](each unit="m") "Positions of the platform's sampling stations in ENU";
  input Real air[nSites,3](each unit="m/s"),water[nSites,3](each unit="m/s");
  input Real surface[nSites](each unit="m"),terrain[nSites](each unit="m");
  parameter Integer nObstacles(min=0)=0 "Static solid boxes received from the world";
  input Real obstacles[nObstacles,7]=zeros(nObstacles,7)
    "Static solid boxes, one Collision box row each: centre and half extents [m], then yaw about up [rad]";
  parameter Real bodyId=0 "A number no other body in the scenario has. It orders two bodies that no axis can part";
  output Real body[8]=zeros(8)
    "This system's own solid: a Collision box row as it was at the start of the step, then its bodyId; zero extent when it has none";
  parameter Integer nBodies(min=0)=0 "Other moving solids this system can receive";
  input Real bodies[nBodies,8]=zeros(nBodies,8)
    "Other systems' body rows; a row of zero extent is no body";
end PartialSystem;
