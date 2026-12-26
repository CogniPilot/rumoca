within Rumoca.Simulation.Robotics;
partial model SeabedSystem "Current, water surface and bed elevation at each station"
  extends WaterSystem;
  Real terrain[nSites]={world.terrain(sites[i,:],time,worldData) for i in 1:nSites} "Terrain height at each site [m]";
end SeabedSystem;
