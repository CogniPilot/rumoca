within RumPakStd.Worlds.Outdoor.CoastalDrive;
model Drive "Drive a Defender from downtown to the coastal highway"
  extends RumPakStd.Entities.GroundVehicle.Defender110.Drive(
    redeclare model Environment=World,
    system(initialState=cat(1,{1.5,-34.0},zeros(19))));
  Rumoca.Simulation.Systems.Render render(nEntities=1, maxLinks=4);
  output RumPakStd.Systems.TrafficLights.Aspect northSouthSignal = world.signals.northSouth;
  output RumPakStd.Systems.TrafficLights.Aspect eastWestSignal = world.signals.eastWest;
equation
  connect(system.rendered, render.entities[1]);
end Drive;
