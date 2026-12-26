within Rumoca.Simulation.Robotics;
partial model AirTerrainSystem "Wind and ground elevation at each station"
  extends SampledBody;
  Real air[nSites,3]={world.air(sites[i,:],time,worldData) for i in 1:nSites} "Air velocity at each site [m/s]";
  Real terrain[nSites]={world.terrain(sites[i,:],time,worldData) for i in 1:nSites} "Terrain height at each site [m]";
end AirTerrainSystem;
