within RumPakStd.Entities.HerringGull;
model System "World-coupled HerringGull"
  extends Rumoca.Simulation.Robotics.WindWaterSystem(final nSites=1,
    spawn(positionENU=Plant.homePosition,heading=Modelica.Constants.pi/2-Plant.homeYaw));
  Plant plant(initialPosition=spawn.positionENU,initialYaw=spawn.yawENU,
    wind=air[1,1:2],waterCurrent=water[1,1:2],seaLevel=surface[1],offset=0,glideOnly=0);
equation
  sites[1,:]=plant.x[1:3];
  // Course x[4] counterclockwise from east (courseE = cos(x[4])), memory[3] nose-up pitch, and
  // memory[1] bank port down (a positive roll rate raises the right wing, side = +1), so the
  // starboard-down roll is -memory[1].
  rendered.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(plant.x[4],plant.memory[3],-plant.memory[1]);
end System;
