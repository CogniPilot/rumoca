within Rumoca.Simulation.Robotics;
partial model AirTerrainSystem "Wind and ground elevation at each station"
  extends SampledBody;
  output Real terrain[nSites]=groundQuery.height "Terrain height at each site [m]";
protected
  Real air[nSites,3]={world.air(sites[i,:],time,world.data) for i in 1:nSites} "Air velocity at each site [m/s]";
  Rumoca.Simulation.Systems.Collision.TerrainQuery groundQuery(
    final nSites=nSites,sites=sites);
end AirTerrainSystem;
