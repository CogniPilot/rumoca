within RumPakStd.Worlds.Ocean.Scenarios;
model WildlifeSwim "Place an aquatic entity in the shared sea, weather and race course"
  extends Mission;
  replaceable model Swimmer=RumPakStd.Entities.GreatWhite.System
    constrainedby Rumoca.Simulation.Robotics.WaterSystem;
  Swimmer animal(id=0,meshId=10);
equation
  connect(animal.rendered,render.entities[1]);
  focus=animal.sites[1,:];
  committeeLoad=zeros(6);
end WildlifeSwim;
