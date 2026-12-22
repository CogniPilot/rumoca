within RumPakStd.Worlds.Utility.Empty;
model DefenderDrive "A Defender 110 on an empty plane"
  extends RumPakStd.Entities.GroundVehicle.Defender110.Drive(redeclare model Environment = World);
  Rumoca.Simulation.Systems.Render render(nEntities=1, maxLinks=4);
equation
  connect(system.rendered, render.entities[1]);
end DefenderDrive;
