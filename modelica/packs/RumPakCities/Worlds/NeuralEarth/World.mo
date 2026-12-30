within RumPakCities.Worlds.NeuralEarth;
model World "Real-time 3D scenery at multiple levels of detail from open map and elevation data"
  extends Rumoca.Simulation.Robotics.GroundPatchWorld(
    site=Rumoca.Weather.Site(world="RumPakCities.Worlds.NeuralEarth.World",orbitalZoom=false));
end World;
