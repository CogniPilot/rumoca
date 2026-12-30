within RumPakCities.Worlds.Survey;
model DefenderDrive "Drive on surveyed terrain"
  extends RumPakStd.Entities.Defender110.Drive(
    redeclare model Environment = World,
    world(sceneryPageSize=160));
  output Real sceneryRadius(unit="m")=4.9 "Enclose the body from its base, one step of travel and page refresh distance";
end DefenderDrive;
