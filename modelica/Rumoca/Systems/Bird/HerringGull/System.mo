within Rumoca.Systems.Bird.HerringGull;
model System "World-coupled HerringGull"
  extends Rumoca.Simulation.PartialSystem(final nSites=1);
  Plant plant(wind=air[1,1:2],waterCurrent=water[1,1:2],seaLevel=surface[1],offset=0,glideOnly=0);
equation
  sites[1,:]=plant.x[1:3];
end System;
