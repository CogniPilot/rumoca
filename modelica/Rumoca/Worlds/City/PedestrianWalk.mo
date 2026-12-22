within Rumoca.Worlds.City;
model PedestrianWalk "Velocity-controlled pedestrian on the city sidewalks"
  inner World world;
  input Real velocityENU[2](each unit="m/s")={1,0};
  Rumoca.Systems.Actors.Walker pedestrian(startXY={-4,7},velocityENU=velocityENU,id=1);
  output Rumoca.Systems.Actors.AnimationState animation=pedestrian.animation;
  Rumoca.Simulation.Core.Systems.Render render(nEntities=1,maxLinks=Rumoca.Systems.Actors.linkCount);
equation
  connect(pedestrian.rendered,render.entities[1]);
end PedestrianWalk;
