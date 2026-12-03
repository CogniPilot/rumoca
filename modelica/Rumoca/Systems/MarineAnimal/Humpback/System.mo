within Rumoca.Systems.MarineAnimal.Humpback;
model System "World-coupled Humpback"
  extends Rumoca.Simulation.PartialSystem(final nSites=1);
  Plant plant(surface=surface[1],current=water[1,1:2],bottomAhead=terrain[1],clock=time,
    boatLoad=zeros(3),pilot=zeros(4),bankCommand=0,directDrive=0,actuators=zeros(5),
    behaviorOffset=0,encounter=zeros(6),burst=1,strokeGain=1);
equation
  sites[1,:]=plant.x[1:3];
end System;
