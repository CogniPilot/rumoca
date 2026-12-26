within Rumoca.Simulation.Robotics;
partial model InteractiveScenario "A placed system with one rendered entity and host controls"
  extends Placement;
  extends Scenario(system(spawn(positionENU=positionENU,heading=heading)));
  Rumoca.Simulation.Systems.Render render(nEntities=1,maxLinks=system.rendered.maxLinks);
equation
  connect(system.rendered,render.entities[1]);
end InteractiveScenario;
