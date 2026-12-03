within Rumoca.Systems.FixedWing.Cubs2;
model System "World-coupled Cubs2"
  extends Rumoca.Simulation.PartialSystem(final nSites=1);
  Plant plant(windENU=air[1,:],floorElevation=terrain[1],ail=0,elev=0,rud=0,thr=0);
equation
  sites[1,:]=plant.position;
end System;
