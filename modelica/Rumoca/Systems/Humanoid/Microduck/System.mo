within Rumoca.Systems.Humanoid.Microduck;
model System "World-coupled Microduck"
  extends Rumoca.Simulation.PartialSystem(final nSites=1);
  Robot plant(floorElevation=terrain[1]);
equation
  sites[1,:]=plant.bodyPosition[1,:];
end System;
