within RumPakStd.Entities.Bird.HerringGull;
model System "World-coupled HerringGull"
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1);
  Real air[nSites,3]={world.air(sites[i,:],time,worldData) for i in 1:nSites} "Air velocity at each site [m/s]";
  Real water[nSites,3]={world.water(sites[i,:],time,worldData) for i in 1:nSites} "Water velocity at each site [m/s]";
  Real surface[nSites]={world.surface(sites[i,:],time,worldData) for i in 1:nSites} "Free-surface height at each site [m]";
  extends Rumoca.Simulation.Robotics.Body;
  Plant plant(wind=air[1,1:2],waterCurrent=water[1,1:2],seaLevel=surface[1],offset=0,glideOnly=0);
equation
  sites[1,:]=plant.x[1:3];
  // Course x[4] counterclockwise from east (courseE = cos(x[4])), memory[3] nose-up pitch, and
  // memory[1] bank port down (a positive roll rate raises the right wing, side = +1), so the
  // starboard-down roll is -memory[1].
  rendered.pose.r=plant.x[1:3];
  rendered.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(plant.x[4],plant.memory[3],-plant.memory[1]);
  rendered.nLinks=0;
end System;
