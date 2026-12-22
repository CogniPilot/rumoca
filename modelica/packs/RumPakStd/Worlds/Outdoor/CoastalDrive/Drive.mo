within RumPakStd.Worlds.Outdoor.CoastalDrive;
model Drive "Drive a Defender from downtown to the coastal highway"
  extends RumPakStd.Entities.GroundVehicle.Defender110.Drive(
    redeclare model Environment=World,
    system(initialState=cat(1,{1.5,-34.0},zeros(19))));
end Drive;
