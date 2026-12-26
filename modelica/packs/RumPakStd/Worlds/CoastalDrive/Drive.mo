within RumPakStd.Worlds.CoastalDrive;
model Drive "Drive a Defender from downtown to the coastal highway"
  extends RumPakStd.Entities.Defender110.Drive(
    redeclare model Environment=World,
    positionENU={1.5,-34,0});
  output RumPakStd.Systems.TrafficLights.Aspect northSouthSignal = world.signals.northSouth;
  output RumPakStd.Systems.TrafficLights.Aspect eastWestSignal = world.signals.eastWest;
end Drive;
