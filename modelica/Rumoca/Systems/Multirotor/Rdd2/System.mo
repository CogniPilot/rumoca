within Rumoca.Systems.Multirotor.Rdd2;
model System "World-coupled Rdd2"
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1);
  Real air[nSites,3] "Air velocity at each site [m/s]";
  Real terrain[nSites] "Terrain height at each site [m]";
  extends Rumoca.Simulation.Robotics.Body;
  Rumoca.Simulation.Core.CommandedSlot command(n=4)
    "Motor commands, normalized 0 to 1, in the plant's motor order";
  Plant plant(windWorld=air[1,:],contactElevation=terrain[1],commands(motor=command.u));
equation
  for i in 1:nSites loop
    air[i,:]=world.air(sites[i,:],time,world.data);
    terrain[i]=world.terrain(sites[i,:],time,world.data);
  end for;
  sites[1,:]=plant.truth.positionWorldEnu_m;
  // The truth quaternion is already the Pose convention: scalar first, body FLU to ENU.
  rendered.pose.r=plant.truth.positionWorldEnu_m;
  rendered.pose.q=plant.truth.quaternionWorldBody;
  rendered.nLinks=0;
end System;
