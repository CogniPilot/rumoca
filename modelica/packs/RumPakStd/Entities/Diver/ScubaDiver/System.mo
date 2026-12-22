within RumPakStd.Entities.Diver.ScubaDiver;
model System "World-coupled ScubaDiver"
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1);
  Real water[nSites,3]={world.water(sites[i,:],time,worldData) for i in 1:nSites} "Water velocity at each site [m/s]";
  Real surface[nSites]={world.surface(sites[i,:],time,worldData) for i in 1:nSites} "Free-surface height at each site [m]";
  Real terrain[nSites]={world.terrain(sites[i,:],time,worldData) for i in 1:nSites} "Terrain height at each site [m]";
  extends Rumoca.Simulation.Robotics.Body;
  Plant plant(currentVelocity=water[1,:],waterLevel=surface[1],bedHeight=terrain[1]);
equation
  sites[1,:]=plant.state[1:3];
  // The plant's attitude is state[7:9], heading counterclockwise from east, nose-up pitch and
  // starboard-down roll: its basis is Rz(heading) Ry(-pitch) Rx(roll) with columns forward, port and dorsal, the composition headingPitchRollToQuat uses.
  rendered.pose.r=plant.state[1:3];
  rendered.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(plant.state[7],plant.state[8],plant.state[9]);
  rendered.nLinks=0;
end System;
