within Rumoca.Simulation.Robotics;
partial model InteractiveScenario "A placed system with one rendered entity and host controls"
  extends Placement;
  input Real sceneWindEast(unit="m/s")=world.windENU[1] "Weather timeline wind toward the east";
  input Real sceneWindNorth(unit="m/s")=world.windENU[2] "Weather timeline wind toward the north";
  input Real sceneSeaState(min=0,max=1)=.45 "Wind sea and independent swell preset";
  extends Scenario(system(spawn(positionENU=positionENU,heading=heading)),
    world(weatherWind={sceneWindEast,sceneWindNorth,world.windENU[3]},seaState=sceneSeaState));
  Rumoca.Simulation.Systems.Render render(nEntities=1,maxLinks=system.rendered.maxLinks);
equation
  connect(system.rendered,render.entities[1]);
end InteractiveScenario;
