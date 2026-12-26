within RumPakStd.Worlds.AucklandTwistedWindTunnel.Examples;
model AircraftInTunnel "Sport Cub exposed to the open jet"
  extends Rumoca.Simulation.Robotics.Scenario(
    redeclare model Environment = RumPakStd.Worlds.AucklandTwistedWindTunnel.TestSection,
    redeclare model PlatformType = RumPakStd.Entities.Cubs2.System);
end AircraftInTunnel;
