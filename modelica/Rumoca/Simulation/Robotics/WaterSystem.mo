within Rumoca.Simulation.Robotics;
partial model WaterSystem "Current and water surface at each station"
  extends SampledBody;
  Real water[nSites,3]={world.water(sites[i,:],time,worldData) for i in 1:nSites} "Water velocity at each site [m/s]";
  Real surface[nSites]={world.surface(sites[i,:],time,worldData) for i in 1:nSites} "Free-surface height at each site [m]";
end WaterSystem;
