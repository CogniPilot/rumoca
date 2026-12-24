within RumPakCities.Worlds.Indianapolis;
model DefenderDrive "Defender 110 driving on the surveyed Indianapolis ground"
  final parameter Integer nPlacedObstacles=64;
  input Real placedObstacles[nPlacedObstacles,7]=zeros(nPlacedObstacles,7)
    "Nearby static buildings in the Render world's east-north-up frame";
  extends RumPakStd.Entities.Defender110.Drive(redeclare model Environment = World,
    system(initialState={-60,0,1.570796327,0,0,0,2.4226605892181396,0,0,0,0,0,0,0,0,0,0,0,0,0,0},
      // Feed the selected placement to the plant before its first held sample.
      plant(previous=if time < system.stepTime then system.initialState else system.held),
      final nObstacles=nPlacedObstacles, obstacles=placedObstacles));
  Rumoca.Simulation.Systems.Render render(nEntities=1, maxLinks=6);
equation
  connect(system.rendered, render.entities[1]);
end DefenderDrive;
