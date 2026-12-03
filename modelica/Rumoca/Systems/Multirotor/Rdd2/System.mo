within Rumoca.Systems.Multirotor.Rdd2;
model System "World-coupled Rdd2"
  extends Rumoca.Simulation.PartialSystem(final nSites=1);
  Plant plant(windWorld=air[1,:],dynamics(contactElevation=terrain[1]),commands(motor=zeros(4)));
equation
  sites[1,:]=plant.truth.positionWorldEnu_m;
end System;
