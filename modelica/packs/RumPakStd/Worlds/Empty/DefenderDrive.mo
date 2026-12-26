within RumPakStd.Worlds.Empty;
model DefenderDrive "A Defender 110 on an empty plane"
  extends RumPakStd.Entities.Defender110.Drive(redeclare model Environment = World);
end DefenderDrive;
