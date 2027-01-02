within Rumoca.Simulation;
package Examples "Scenarios: a world, entities and the connects between them"
  extends Modelica.Icons.ExamplesPackage;

  model Buoy "A minimal entity: a buoy bobbing at a fixed place"
    extends Robotics.Body;
    parameter Real e = 0, n = 0;
  equation
    rendered.pose.r = {e, n, 0.1*sin(time)};
    rendered.pose.q = {1, 0, 0, 0};
    rendered.nLinks = 0;
    annotation(Documentation(info="<html>
<p>Set e and n in metres to fix the horizontal position. The up coordinate oscillates between
−0.1 and 0.1 m with angular frequency 1 rad/s. The motion is prescribed and needs no wave
model.</p>
</html>"));
  end Buoy;

  model TwoBuoys "Two entities rendered through one Render System"
    Buoy a(id=1, e=0), b(id=2, e=5);
    Rumoca.Simulation.Systems.Render render(nEntities=2);
  equation
    connect(a.rendered, render.entities[1]);
    connect(b.rendered, render.entities[2]);
    annotation(experiment(StopTime=1),
      Documentation(info="<html>
<p>Each buoy connects to a different entry of the same two-entity render system. Over the
one-second experiment their vertical coordinates agree while their east coordinates stay 5 m
apart.</p>
</html>"));
  end TwoBuoys;
  model Drifter "An entity that drifts with the world's water at its own position"
    extends Robotics.Body;
    outer Robotics.EarthWorld world;
  protected
    Real r[3](each start=0, each fixed=true);
  equation
    der(r) = world.water(r, time, world.data);
    rendered.pose.r = r;
    rendered.pose.q = {1, 0, 0, 0};
    rendered.nLinks = 0;
    annotation(Documentation(info="<html>
<p>The three position components start at zero. Their derivatives equal the local water
velocity supplied by the enclosing world. Supply an inner world with a water function, as in
<a href=\"modelica://Rumoca.Simulation.Examples.DrifterInCurrent\">DrifterInCurrent</a>.</p>
</html>"));
  end Drifter;

  model CurrentWorld "A world with a uniform 0.5 m/s east current"
    extends Robotics.EarthWorld(redeclare function water = uniformCurrent);
    function uniformCurrent "Constant eastward water velocity in metres per second"
      extends Core.Fields.VectorField;
    algorithm
      v := {0.5, 0, 0};
      annotation(Documentation(info="<html>
<p>The returned east, north and up velocity components are {0.5,0,0} m/s. The position, time
and field data arguments have no effect in this constant-field example.</p>
</html>"));
    end uniformCurrent;
    annotation(Documentation(info="<html>
<p>Use this world as the inner provider for a drifter. It returns a uniform eastward current
of 0.5 m/s at every position and time. Other fields keep their inherited definitions.</p>
</html>"));
  end CurrentWorld;

  model DrifterInCurrent "Fields are Resources: the drifter reads the world's water"
    inner CurrentWorld world;
    Drifter drifter(id=1);
    annotation(experiment(StopTime=2),
      Documentation(info="<html>
<p>The drifter starts at the origin. Integrating the current of 0.5 m/s over the default 2 s
gives a final <code>drifter.rendered.pose.r</code> of {1,0,0} m in east, north and up
order.</p>
</html>"));
  end DrifterInCurrent;

  model DrifterOnLand "A world with no water: the drifter's call reaches the NoWater sentinel"
    model Dry "Example world without a water provider"
      extends Robotics.EarthWorld;
      annotation(Documentation(info="<html>
<p>This world deliberately keeps the inherited missing-water assertion. The enclosing example
requests that field to exercise the failure case.</p>
</html>"));
    end Dry;
    inner Dry world;
    Drifter drifter(id=1);
    annotation(experiment(StopTime=1),
      Documentation(info="<html>
<p>This is a negative test. The inherited water function raises an assertion when the drifter
asks for a current. A missing water field differs from a supplied field with zero velocity.
Use <a href=\"modelica://Rumoca.Simulation.Examples.DrifterInCurrent\">DrifterInCurrent</a>
for a working provider.</p>
</html>"));
  end DrifterOnLand;
  model Turntable "An entity turning in place at 0.5 rad/s"
    extends Robotics.Body;
  equation
    rendered.pose.r = {2, 3, 1};
    rendered.pose.q = {cos(0.25*time), 0, 0, sin(0.25*time)};
    rendered.nLinks = 0;
    annotation(Documentation(info="<html>
<p>The origin stays at {2,3,1} m. The scalar-first unit quaternion encodes a rotation around
the up axis of 0.5 rad/s. Its sine and cosine use half the physical angle.</p>
</html>"));
  end Turntable;

  model Camera "A camera with no motion of its own"
    extends Robotics.MountedEntity;
  equation
    rendered.nLinks = 0;
    annotation(Documentation(info="<html>
<p>Connect the mount to a parent pose. The inherited attachment supplies the camera motion.
This example publishes a pose without computing an image.</p>
</html>"));
  end Camera;

  model MountedCamera "Mountable: a camera 0.5 m forward and 0.2 m up on a turning parent, both rendered"
    Turntable base(id=1);
    Camera camera(id=2, offset={0.5, 0, 0.2});
    Rumoca.Simulation.Systems.Render render(nEntities=2);
  equation
    connect(base.rendered, camera.mount);
    connect(base.rendered, render.entities[1]);
    connect(camera.rendered, render.entities[2]);
    annotation(experiment(StopTime=4),
      Documentation(info="<html>
<p>The offset is expressed in the rotating base frame. The camera traces a horizontal arc of
radius 0.5 m at a constant height of 1.2 m. At the 4 s stop time the base has turned through 2
radians.</p>
</html>"));
  end MountedCamera;
  model ConstantCommand "A command source holding fixed values"
    parameter Integer n(min=0)=0;
    parameter Real value[n]=zeros(n);
    Core.CommandedPort command(n=n);
  equation
    command.u = value;
    annotation(Documentation(info="<html>
<p>Set n to the receiving slot width and provide n values in the units the receiver expects.
The command stays fixed for the entire run. The default n of zero creates an empty vector.</p>
</html>"));
  end ConstantCommand;

  model Glider "An entity flying east at 2 m/s, 10 m up"
    extends Robotics.Body;
  equation
    rendered.pose.r = {2*time, 0, 10};
    rendered.pose.q = {1, 0, 0, 0};
    rendered.nLinks = 0;
    annotation(Documentation(info="<html>
<p>The prescribed pose moves east at 2 m/s at a fixed height of 10 m. The position reaches the
centre of the example hill after 5 s. No aerodynamic forces enter the motion.</p>
</html>"));
  end Glider;

  model Altimeter "A Sensed entity: reports its height above terrain"
    extends Robotics.MountedEntity;
    Robotics.SensedPort sensed(nTruth=1);
    output Real height(unit="m") = sensed.truth[1];
  equation
    sensed.pose = rendered.pose;
    rendered.nLinks = 0;
    annotation(Documentation(info="<html>
<p>Connect the mount to the parent and the sensed port to the altimetry system. The first
truth channel supplies vertical height above terrain in metres at the sensor position.</p>
</html>"));
  end Altimeter;

  model HillWorld "A world whose terrain is a 3 m Gaussian hill at 10 m east"
    extends Robotics.EarthWorld(redeclare function terrain = hill);
    function hill "Gaussian elevation profile in metres"
      extends Core.Fields.ScalarField;
    algorithm
      value := 3*exp(-((r[1] - 10)/4)^2);
      annotation(Documentation(info="<html>
<p>Evaluate the Gaussian profile using the east component of position in metres. North,
altitude and time have no effect. The returned terrain height is in metres.</p>
</html>"));
    end hill;
    annotation(Documentation(info="<html>
<p>Terrain height depends only on east position. The peak is 3 m at 10 m east and the height
falls to 3/e metres at 6 and 14 m east. This gives a known profile for an altimeter test.</p>
</html>"));
  end HillWorld;

  model AltimeterOverHill "Sensed: an altimeter 0.5 m under a glider reads its height over a hill"
    inner HillWorld world;
    Glider glider(id=1);
    Altimeter altimeter(id=2, offset={0, 0, -0.5});
    Rumoca.Simulation.Systems.Altimetry altimetry(nSensors=1);
  equation
    connect(glider.rendered, altimeter.mount);
    connect(altimeter.sensed, altimetry.sensors[1]);
    annotation(experiment(StopTime=10),
      Documentation(info="<html>
<p>The glider crosses the 3 m summit at 5 s. Subtract the 0.5 m downward mounting offset and
the terrain height from the 10 m flight height. The expected minimum
<code>altimeter.height</code> is 6.5 m.</p>
</html>"));
  end AltimeterOverHill;
  model Ball "A Collidable entity: a sphere pushed apart by a contact spring"
    extends Robotics.Body;
    parameter Real r0[3] = zeros(3), v0[3] = zeros(3);
    parameter Modelica.Units.SI.Length radius = 0.5;
    parameter Modelica.Units.SI.Mass mass = 1;
    parameter Real stiffness(unit="N/m") = 1e4;
    Robotics.CollidablePort collidable;
  protected
    Modelica.Units.SI.Position r[3](start=r0, each fixed=true);
    Modelica.Units.SI.Velocity v[3](start=v0, each fixed=true);
  equation
    der(r) = v;
    // Rows past nContacts are masked: they are weighted out, never read as contacts.
    mass*der(v) = {sum((if k <= collidable.nContacts then 1 else 0)*stiffness
      *noEvent(max(0, -collidable.contacts[k, 7]))*collidable.contacts[k, 3 + c]
      for k in 1:collidable.maxContacts) for c in 1:3};
    collidable.sphere = cat(1, r, {radius});
    rendered.pose.r = r;
    rendered.pose.q = {1, 0, 0, 0};
    rendered.nLinks = 0;
    annotation(Documentation(info="<html>
<p>Supply an initial centre and velocity in metres and m/s. Each active contact contributes a
normal force proportional to penetration. With the default stiffness of 10000 N/m, 1 mm of
penetration contributes 10 N. The example omits gravity and damping.</p>
</html>"));
  end Ball;

  model BallsCollide "Collidable: two balls meet head on at 1 m/s each and bounce apart"
    Ball a(id=1, r0={-2, 0, 0}, v0={1, 0, 0}, collidable(maxContacts=1));
    Ball b(id=2, r0={2, 0, 0}, v0={-1, 0, 0}, collidable(maxContacts=1));
    Rumoca.Simulation.Systems.Collision collision(nEntities=2);
  equation
    connect(a.collidable, collision.bodies[1]);
    connect(b.collidable, collision.bodies[2]);
    annotation(experiment(StopTime=4),
      Documentation(info="<html>
<p>The centres start 4 m apart. The two radii sum to 1 m and the closing speed is 2 m/s, so
first contact occurs at 1.5 s. The spring allows a short overlap while reversing the
velocities.</p>
</html>"));
  end BallsCollide;
  annotation(Documentation(info="<html>
<p>Start with
<a href=\"modelica://Rumoca.Simulation.Examples.DrifterInCurrent\">DrifterInCurrent</a>. Its
position follows a constant water velocity, so the expected displacement is easy to calculate.
Compare <a href=\"modelica://Rumoca.Simulation.Examples.DrifterOnLand\">DrifterOnLand</a> to
see how an unavailable field is reported.
<a href=\"modelica://Rumoca.Simulation.Examples.TwoBuoys\">TwoBuoys</a> shows how two entities
share a renderer.</p>
</html>"));
end Examples;
