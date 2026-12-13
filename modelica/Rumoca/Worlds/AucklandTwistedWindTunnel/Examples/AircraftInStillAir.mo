within Rumoca.Worlds.AucklandTwistedWindTunnel.Examples;
model AircraftInStillAir "The same Sport Cub in still air"
  extends Rumoca.Simulation.Robotics.Scenario(
    redeclare model PlatformType = Rumoca.Systems.FixedWing.Cubs2.System);
end AircraftInStillAir;
