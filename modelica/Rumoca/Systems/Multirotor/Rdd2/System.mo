within Rumoca.Systems.Multirotor.Rdd2;
model System "World-coupled Rdd2"
  extends Rumoca.Simulation.PartialSystem(final nSites=1);
  extends Rumoca.Simulation.Interfaces.Entity;
  Rumoca.Simulation.Interfaces.CommandedSlot command(n=4)
    "Motor commands, normalized 0 to 1, in the plant's motor order";
  Plant plant(windWorld=air[1,:],contactElevation=terrain[1],commands(motor=command.u));
equation
  sites[1,:]=plant.truth.positionWorldEnu_m;
  // The truth quaternion is already the Pose convention: scalar first, body FLU to ENU.
  rendered.pose.r=plant.truth.positionWorldEnu_m;
  rendered.pose.q=plant.truth.quaternionWorldBody;
  rendered.nLinks=0;
end System;
