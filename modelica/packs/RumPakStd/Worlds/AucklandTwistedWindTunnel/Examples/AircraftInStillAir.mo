within RumPakStd.Worlds.AucklandTwistedWindTunnel.Examples;
model AircraftInStillAir "The same Sport Cub in still air"
  extends Rumoca.Simulation.Robotics.Scenario(
    redeclare model PlatformType = RumPakStd.Entities.Cubs2.System);
end AircraftInStillAir;
