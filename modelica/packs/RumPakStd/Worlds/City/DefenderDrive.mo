within RumPakStd.Worlds.City;
model DefenderDrive "A Defender 110 driven through simulation inputs at the downtown junction"
  extends RumPakStd.Entities.Defender110.Drive(redeclare model Environment = World, final nPlacedObstacles=16);
  output RumPakStd.Systems.TrafficLights.Aspect northSouthSignal = world.signals.northSouth "Aspect shown to north-south traffic";
  output RumPakStd.Systems.TrafficLights.Aspect eastWestSignal = world.signals.eastWest "Aspect shown to east-west traffic";
  annotation(Documentation(info="<html><p>The runtime a simulation host loads to drive in City: the Defender 110 drive scenario with City as its world, and the junction's signal aspects as outputs.</p></html>"));
end DefenderDrive;
