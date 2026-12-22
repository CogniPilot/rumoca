within Rumoca.Worlds.City;
model PedestrianWalk "Velocity-controlled pedestrian on the city sidewalks"
  inner World world;
  input Rumoca.Systems.Actors.Appearance appearance;
  input Real spawnOffset[2]=zeros(2);
  input Real nearby[4,8]=zeros(4,8) "Four nearest actor body rows";
  output Real actorBody[8]=pedestrian.body;
  output Integer look[4]=pedestrian.look;
  input Real velocityENU[2](each unit="m/s")={1,0};
  Rumoca.Systems.Actors.Walker pedestrian(nBodies=4,bodies=nearby,appearance=appearance,spawnOffset=spawnOffset,startXY={-4,7},velocityENU=velocityENU,id=1);
  output Rumoca.Systems.Actors.AnimationState animation=pedestrian.animation;
  Rumoca.Simulation.Core.Systems.Render render(nEntities=1,maxLinks=Rumoca.Systems.Actors.linkCount);
equation
  connect(pedestrian.rendered,render.entities[1]);
end PedestrianWalk;
