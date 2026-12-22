within Rumoca.Worlds.AucklandTwistedWindTunnel.Examples;
model AircraftInTunnel "Sport Cub exposed to the open jet"
  extends Rumoca.Simulation.Robotics.Scenario(
    redeclare model Environment = Rumoca.Worlds.AucklandTwistedWindTunnel.World,
    redeclare model PlatformType = Rumoca.Entities.FixedWing.Cubs2.System);
end AircraftInTunnel;
