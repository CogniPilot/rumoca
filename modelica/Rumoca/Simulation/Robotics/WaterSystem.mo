within Rumoca.Simulation.Robotics;
partial model WaterSystem "Current and water surface at each station"
  extends SampledBody;
  output Real surface[nSites]={world.surface(sites[i,:],time,world.data) for i in 1:nSites} "Free-surface height at each site [m]";
protected
  Real water[nSites,3]={world.water(sites[i,:],time,world.data) for i in 1:nSites} "Water velocity at each site [m/s]";
end WaterSystem;
