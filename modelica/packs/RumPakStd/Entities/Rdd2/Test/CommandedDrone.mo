within RumPakStd.Entities.Rdd2.Test;
model CommandedDrone "Commanded: the RDD2 lifts off on 0.8 at all four motors over flat ground"
  // Hover needs 4*Ct*(u*omegaMax)^2 = m*g, so u = 0.688 for the RDD2 (2 kg, Ct 8.55e-6, omegaMax 1100).
  parameter Real throttle = 0.8;
  inner Rumoca.Simulation.Robotics.UniformWorld world(floorHeight=0) "Flat ground, still air, no water";
  RumPakStd.Entities.Rdd2.System drone;
  Rumoca.Simulation.Examples.ConstantCommand pilot(n=4, value=fill(throttle, 4));
  Rumoca.Simulation.Systems.Render render(nEntities=1, maxLinks=drone.rendered.maxLinks);
equation
  connect(pilot.command, drone.command);
  connect(drone.rendered, render.entities[1]);
  when time >= 0.1 then
    assert(render.nLinks[1] == 4, "Publish all four propeller poses");
    assert(drone.bladeAngle[1] > 1 and drone.bladeAngle[3] > 1 and
           drone.bladeAngle[2] < -1 and drone.bladeAngle[4] < -1,
           "Opposite corners turn together in FLU motor order");
  end when;
  annotation(experiment(StopTime=2));
end CommandedDrone;
