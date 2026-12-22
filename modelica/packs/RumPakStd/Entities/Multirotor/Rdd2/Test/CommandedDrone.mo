within RumPakStd.Entities.Multirotor.Rdd2.Test;
model CommandedDrone "Commanded: the RDD2 lifts off on 0.8 at all four motors over flat ground"
  // Hover needs 4*Ct*(u*omegaMax)^2 = m*g, so u = 0.688 for the RDD2 (2 kg, Ct 8.55e-6, omegaMax 1100).
  parameter Real throttle = 0.8;
  inner Rumoca.Simulation.Robotics.UniformWorld world(floorHeight=0) "Flat ground, still air, no water";
  RumPakStd.Entities.Multirotor.Rdd2.System drone;
  Rumoca.Simulation.Examples.ConstantCommand pilot(n=4, value=fill(throttle, 4));
  Rumoca.Simulation.Systems.Render render(nEntities=1);
equation
  connect(pilot.command, drone.command);
  connect(drone.rendered, render.entities[1]);
  annotation(experiment(StopTime=2));
end CommandedDrone;
