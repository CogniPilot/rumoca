within Rumoca.Simulation;
package Examples "Scenarios: a world, entities and the connects between them"
  extends Modelica.Icons.ExamplesPackage;

  model Buoy "A minimal entity: a buoy bobbing at a fixed place"
    extends Interfaces.Entity;
    parameter Real e = 0, n = 0;
  equation
    rendered.pose.r = {e, n, 0.1*sin(time)};
    rendered.pose.q = {1, 0, 0, 0};
    rendered.nLinks = 0;
  end Buoy;

  model TwoBuoys "Two entities rendered through one Render System"
    Buoy a(id=1, e=0), b(id=2, e=5);
    Systems.Render render(nEntities=2);
  equation
    connect(a.rendered, render.entities[1]);
    connect(b.rendered, render.entities[2]);
    annotation(experiment(StopTime=1));
  end TwoBuoys;
  model Drifter "An entity that drifts with the world's water at its own position"
    extends Interfaces.Entity;
    outer Resources.World world;
    Real r[3](each start=0, each fixed=true);
  equation
    der(r) = world.water(r, time);
    rendered.pose.r = r;
    rendered.pose.q = {1, 0, 0, 0};
    rendered.nLinks = 0;
  end Drifter;

  model CurrentWorld "A world with a uniform 0.5 m/s east current"
    extends Resources.World(redeclare function water = uniformCurrent);
    function uniformCurrent
      extends Resources.Fields.VectorField;
    algorithm
      v := {0.5, 0, 0};
    end uniformCurrent;
  end CurrentWorld;

  model DrifterInCurrent "Fields are Resources: the drifter reads the world's water"
    inner CurrentWorld world;
    Drifter drifter(id=1);
    annotation(experiment(StopTime=2));
  end DrifterInCurrent;

  model DrifterOnLand "A world with no water: the drifter's call reaches the NoWater sentinel"
    model Dry
      extends Resources.World;
    end Dry;
    inner Dry world;
    Drifter drifter(id=1);
    annotation(experiment(StopTime=1));
  end DrifterOnLand;
end Examples;
