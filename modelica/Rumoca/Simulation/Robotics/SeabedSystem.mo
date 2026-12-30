within Rumoca.Simulation.Robotics;
partial model SeabedSystem "Current, water surface and bed elevation at each station"
  extends WaterSystem;
  output Real terrain[nSites]=groundQuery.height "Terrain height at each site [m]";
protected
  Rumoca.Simulation.Systems.Collision.TerrainQuery groundQuery(
    final nSites=nSites,sites=sites);
end SeabedSystem;
