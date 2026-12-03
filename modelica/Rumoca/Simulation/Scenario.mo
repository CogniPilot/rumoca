within Rumoca.Simulation;
model Scenario "Place a catalog system in a world"
  replaceable model Environment = Rumoca.Simulation.UniformEnvironment constrainedby Rumoca.Simulation.PartialEnvironment;
  replaceable model PlatformType = Rumoca.Simulation.FieldProbe constrainedby Rumoca.Simulation.PartialSystem;
  PlatformType system(air=world.air,water=world.water,surface=world.surface,terrain=world.terrain);
  Environment world(final nSites=system.nSites,sites=system.sites);
end Scenario;
