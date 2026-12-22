within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel.Examples;
model AircraftInTunnel "Sport Cub exposed to the open jet"
  extends Rumoca.Simulation.Robotics.Scenario(
    redeclare model Environment = RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel.World,
    redeclare model PlatformType = RumPakStd.Entities.FixedWing.Cubs2.System);
end AircraftInTunnel;
