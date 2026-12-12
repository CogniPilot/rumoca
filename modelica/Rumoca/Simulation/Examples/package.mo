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
  model Glider "An entity flying east at 2 m/s, 10 m up"
    extends Interfaces.Entity;
  equation
    rendered.pose.r = {2*time, 0, 10};
    rendered.pose.q = {1, 0, 0, 0};
    rendered.nLinks = 0;
  end Glider;

  model Altimeter "A Sensed entity: reports its height above terrain"
    extends Interfaces.MountedEntity;
    Interfaces.SensedPort sensed(nTruth=1);
    output Real height(unit="m") = sensed.truth[1];
  equation
    sensed.pose = rendered.pose;
    rendered.nLinks = 0;
  end Altimeter;

  model HillWorld "A world whose terrain is a 3 m Gaussian hill at 10 m east"
    extends Resources.World(redeclare function terrain = hill);
    function hill
      extends Resources.Fields.ScalarField;
    algorithm
      value := 3*exp(-((r[1] - 10)/4)^2);
    end hill;
  end HillWorld;

  model AltimeterOverHill "Sensed: an altimeter 0.5 m under a glider reads its height over a hill"
    inner HillWorld world;
    Glider glider(id=1);
    Altimeter altimeter(id=2, offset={0, 0, -0.5});
    Systems.Altimetry altimetry(nSensors=1);
  equation
    connect(glider.rendered, altimeter.mount);
    connect(altimeter.sensed, altimetry.sensors[1]);
    annotation(experiment(StopTime=10));
  end AltimeterOverHill;
  model Ball "A Collidable entity: a sphere pushed apart by a contact spring"
    extends Interfaces.Entity;
    parameter Real r0[3] = zeros(3), v0[3] = zeros(3);
    parameter Modelica.Units.SI.Length radius = 0.5;
    parameter Modelica.Units.SI.Mass mass = 1;
    parameter Real stiffness(unit="N/m") = 1e4;
    Interfaces.CollidablePort collidable;
    Modelica.Units.SI.Position r[3](start=r0, each fixed=true);
    Modelica.Units.SI.Velocity v[3](start=v0, each fixed=true);
  equation
    der(r) = v;
    mass*der(v) = {sum(stiffness*noEvent(max(0, -collidable.contacts[k, 7]))*collidable.contacts[k, 3 + c]
      for k in 1:collidable.maxContacts) for c in 1:3};
    collidable.sphere = cat(1, r, {radius});
    rendered.pose.r = r;
    rendered.pose.q = {1, 0, 0, 0};
    rendered.nLinks = 0;
  end Ball;

  model BallsCollide "Collidable: two balls meet head on at 1 m/s each and bounce apart"
    Ball a(id=1, r0={-2, 0, 0}, v0={1, 0, 0}, collidable(maxContacts=1));
    Ball b(id=2, r0={2, 0, 0}, v0={-1, 0, 0}, collidable(maxContacts=1));
    Systems.Collision collision(nEntities=2);
  equation
    connect(a.collidable, collision.bodies[1]);
    connect(b.collidable, collision.bodies[2]);
    annotation(experiment(StopTime=4));
  end BallsCollide;
end Examples;
