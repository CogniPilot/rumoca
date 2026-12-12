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
  model Turntable "An entity turning in place at 0.5 rad/s"
    extends Interfaces.Entity;
  equation
    rendered.pose.r = {2, 3, 1};
    rendered.pose.q = {cos(0.25*time), 0, 0, sin(0.25*time)};
    rendered.nLinks = 0;
  end Turntable;

  model Camera "A camera with no motion of its own"
    extends Interfaces.MountedEntity;
  equation
    rendered.nLinks = 0;
  end Camera;

  model MountedCamera "Mountable: a camera 0.5 m forward and 0.2 m up on a turning parent, both rendered"
    Turntable base(id=1);
    Camera camera(id=2, offset={0.5, 0, 0.2});
    Systems.Render render(nEntities=2);
  equation
    connect(base.rendered, camera.mount);
    connect(base.rendered, render.entities[1]);
    connect(camera.rendered, render.entities[2]);
    annotation(experiment(StopTime=4));
  end MountedCamera;
  model ConstantCommand "A command source holding fixed values"
    parameter Integer n(min=0)=0;
    parameter Real value[n]=zeros(n);
    Interfaces.CommandedPort command(n=n);
  equation
    command.u = value;
  end ConstantCommand;

  model CommandedDrone "Commanded: the RDD2 lifts off on 0.8 at all four motors over flat ground"
    // Hover needs 4*Ct*(u*omegaMax)^2 = m*g, so u = 0.688 for the RDD2 (2 kg, Ct 8.55e-6, omegaMax 1100).
    parameter Real throttle = 0.8;
    Rumoca.Systems.Multirotor.Rdd2.System drone(air={{0,0,0}}, water={{0,0,0}}, surface={-100}, terrain={0});
    ConstantCommand pilot(n=4, value=fill(throttle, 4));
    Systems.Render render(nEntities=1);
  equation
    connect(pilot.command, drone.command);
    connect(drone.rendered, render.entities[1]);
    annotation(experiment(StopTime=2));
  end CommandedDrone;
end Examples;
