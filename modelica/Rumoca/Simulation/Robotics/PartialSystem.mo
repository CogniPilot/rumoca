within Rumoca.Simulation.Robotics;
partial model PartialSystem "World-facing interface of a catalog system in an Earth-like world"
  outer Rumoca.Simulation.Robotics.EarthWorld world "The world this system is placed in";
  Real worldData[world.nData]=world.data "The world's data, which this system's field calls read";
  FixedPose spawn "Initial world placement, before applying the entity's local ground or water offset";
  parameter Integer nSites(min=1)=1 "Number of places where this system samples the world's fields";
  Real sites[nSites,3](each unit="m") "Positions of the system's sampling stations in ENU";
  parameter Integer nObstacles(min=0)=world.collision.nBoxes "Static solid boxes received from the world";
  Real obstacles[nObstacles,7]=world.collision.boxes
    "Static solid boxes, one Collision box row each: centre and half extents [m], then yaw about up [rad]";
  parameter Real bodyId=0 "A number no other body in the scenario has. It orders two bodies that no axis can part";
  output Real body[8]=zeros(8)
    "This system's own solid: a Collision box row as it was at the start of the step, then its bodyId; zero extent when it has none";
  parameter Integer nBodies(min=0)=0 "Other moving solids this system can receive";
  input Real bodies[nBodies,8]=zeros(nBodies,8)
    "Other systems' body rows; a row of zero extent is no body";
  annotation(Documentation(info="<html><p>A system reads each field it needs from <code>world</code> at its own sites,
declaring it as, e.g., <code>Real water[nSites,3]={world.water(sites[i,:],time,world.data) for i in 1:nSites}</code>.
A field it never reads is never called, so a world that lacks it (a dry city has no water) stops only a system that
reads it, and by name.</p></html>"));
end PartialSystem;
