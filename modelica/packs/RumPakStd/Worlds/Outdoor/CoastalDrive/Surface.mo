within RumPakStd.Worlds.Outdoor.CoastalDrive;
model Surface "Renderer-independent terrain and shoreline samples"
  input Real east(unit="m")=0;
  input Real north(unit="m")=0;
  output Real elevation(unit="m")=Layout.elevation(east,north);
  output Real shorelineEast(unit="m")=Layout.shoreEast(north);
  output Real meanWaterHeight(unit="m")=Layout.seaLevel;
  output Real beachSlope=Layout.beachSlope;
end Surface;
