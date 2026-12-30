within RumPakCities.Worlds.Indianapolis;
model DefenderDrive "Defender 110 driving on the surveyed Indianapolis ground"
  extends RumPakStd.Entities.Defender110.Drive(redeclare model Environment = World,
    positionENU={-60,0,2.4226605892181396},heading=Modelica.Constants.pi/2);
end DefenderDrive;
