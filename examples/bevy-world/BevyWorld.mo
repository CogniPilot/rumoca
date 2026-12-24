model BevyWorld "Small world for the Bevy FMI interface test"
  import ECS = Rumoca.Simulation.Core;

  model Marker
    extends ECS.Entity;
    input Real offset;
  equation
    rendered.pose.r = {offset, 1, 2};
    rendered.pose.q = {1, 0, 0, 0};
    rendered.nLinks = 0;
  end Marker;

  input Real drive(unit="m/s") = 1;
  Real distance(unit="m", start=0, fixed=true);
  Marker moving(id=1, meshId=1, offset=distance);
  Marker fixedMarker(id=2, meshId=1, offset=3);
  Rumoca.Simulation.Systems.Render render(nEntities=2);
equation
  der(distance) = drive;
  connect(moving.rendered, render.entities[1]);
  connect(fixedMarker.rendered, render.entities[2]);
end BevyWorld;
