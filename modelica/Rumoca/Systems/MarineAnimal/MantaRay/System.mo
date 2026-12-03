within Rumoca.Systems.MarineAnimal.MantaRay;
model System "World-coupled MantaRay"
  extends Rumoca.Simulation.PartialSystem(final nSites=1);
  Plant plant(currentVelocity=water[1,:],waterLevel=surface[1],bedHeight=terrain[1]);
equation
  sites[1,:]=plant.state[1:3];
end System;
