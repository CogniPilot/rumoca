within Rumoca.Simulation.Robotics;
partial model WindWaterSystem "Wind, current and water surface at each station"
  extends WaterSystem;
  Real air[nSites,3]={world.air(sites[i,:],time,worldData) for i in 1:nSites} "Air velocity at each site [m/s]";
end WindWaterSystem;
