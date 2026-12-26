within RumPakCities.Worlds.Indianapolis;
model DefenderDrive "Defender 110 driving on the surveyed Indianapolis ground"
  extends RumPakStd.Entities.Defender110.Drive(redeclare model Environment = World,
    positionENU={-60,0,2.4226605892181396},heading=Modelica.Constants.pi/2,
    system(
      // Feed the selected placement to the plant before its first held sample.
      plant(previous=if time < system.stepTime then system.initialState else system.held)));
end DefenderDrive;
