within Rumoca.Simulation;
package Robotics "The Earth-bound robotics layer: ENU/FLU bodies, sensing, collision and Earth-like worlds"
  extends Modelica.Icons.Package;

  function headingPitchRollToQuat "Pose quaternion from heading, nose-up pitch and starboard-down roll"
    input Real heading(unit="rad") "Counterclockwise from east";
    input Real pitch(unit="rad") "Nose up";
    input Real roll(unit="rad") "Starboard (right) side down";
    output Real q[4] "Scalar first, body forward-left-up into ENU";
  algorithm
    // Rz(heading) Ry(-pitch) Rx(roll) in forward-left-up axes: a positive turn about the left
    // axis lowers the nose, and a positive turn about the forward axis lowers the right side.
    q := Rumoca.LieGroups.SO3.EulerB321.to_Quat({heading, -pitch, roll});
  end headingPitchRollToQuat;

  partial model Body "An entity in an Earth world: its Rendered pose is ENU, its body axes forward, left and up"
    extends Core.Entity;
  protected
    Real quaternionNorm = rendered.pose.q*rendered.pose.q;
  equation
    assert(abs(quaternionNorm - 1) < 1e-9, "entity " + String(id) + ": pose quaternion is not a unit quaternion");
    annotation(Documentation(info="<html>
<p>Define the rendered position in east, north and up coordinates and rotate the forward, left
and up body axes with a scalar-first unit quaternion. The model checks that the squared
quaternion norm differs from one by less than 1e−9.</p>
</html>"));
  end Body;

  partial model MountedEntity "A body attached to a parent entity at a fixed or moving mount"
    extends Body;
    parameter Modelica.Units.SI.Position offset[3] = zeros(3)
      "Mount point in the parent's body frame (forward, left, up)";
    parameter Real offsetRotation[4] = {1, 0, 0, 0}
      "Unit quaternion, scalar first, rotating this entity's body frame into the parent's";
    input Real mountPosition[3]=offset "Location of the attachment, including any motion along the parent";
    input Real mountAttitude[4]=offsetRotation "Local attachment orientation, WXYZ";
    Core.RenderedSlot mount "Connect the parent's rendered port here";
  equation
    // The pose is the parent's composed with the mount: no state of its own, so a chain
    // of mounts is acyclic by construction (a cycle is an algebraic loop).
    rendered.pose.r = mount.pose.r + Rumoca.LieGroups.SO3.Quat.rotate(mount.pose.q, mountPosition);
    rendered.pose.q = Rumoca.LieGroups.SO3.Quat.product(mount.pose.q, mountAttitude);
    annotation(Documentation(info="<html>
<p>Express the mount offset in the parent’s body axes. The default rotation aligns child and
parent. Override <code>mountPosition</code> for a moving attachment.
<a href=\"modelica://Rumoca.Simulation.Examples.MountedCamera\">MountedCamera</a> shows a
fixed offset on a moving base.</p>
</html>"));
  end MountedEntity;

  connector SensedPort "Entity side of the Sensed Component: the sensor's pose out, its ground truth in"
    extends Core.PartialComponent(version=1);
    parameter Integer nTruth(min=0)=0 "Ground-truth values the System returns";
    output Core.Pose pose "Sensor pose";
    input Real truth[nTruth] "Ground truth for this sensor, in the order and units the System documents";
    annotation(Documentation(info="<html><p>The sensor supplies its pose. The world samples the environment there and returns <code>nTruth</code> values in <code>truth</code>. The sensor model can then apply its own calibration and noise.</p></html>"));
  end SensedPort;
  connector SensedSlot "System side of the Sensed Component"
    extends Core.PartialComponent(version=1);
    parameter Integer nTruth(min=0)=0;
    input Core.Pose pose;
    output Real truth[nTruth];
    annotation(Documentation(info="<html>
<p>Read the sensor pose to sample the world at the correct site. Return the resulting quantities in <code>truth</code> using the units and order expected by the sensor. Set <code>nTruth</code> to the number of values per sample.</p>
<p>Connect to <a href=\"modelica://Rumoca.Simulation.Robotics.SensedPort\">SensedPort</a>.</p>
</html>"));
  end SensedSlot;

  type Motion = enumeration(
    Static "Fixed to the world",
    Kinematic "Pose and velocity prescribed by a model",
    Dynamic "Responds to forces and moments");

  connector ShellPort "Entity kinematics and resultant contact load, ENU"
    extends Core.PartialComponent(version=1);
    output Real position[3](each unit="m") "Owner origin in world coordinates";
    output Real rotation[3,3] "Owner to world rotation";
    output Real velocity[3](each unit="m/s") "Velocity at the origin, in world axes";
    output Real spin[3](each unit="rad/s") "Angular velocity in world axes";
    input Real wrench[6] "World force [N] and moment at the origin [N.m]";
    annotation(Documentation(info="<html><p>Supply the pose, linear velocity and angular velocity of a moving collision shell. The collision system returns a six-element load in world axes. The first three entries give force in newtons and the last three give moment about the owner origin in newton metres.</p></html>"));
  end ShellPort;
  connector ShellSlot "Collision system side of a shell"
    extends Core.PartialComponent(version=1);
    input Real position[3](each unit="m"),rotation[3,3];
    input Real velocity[3](each unit="m/s"),spin[3](each unit="rad/s");
    output Real wrench[6];
    annotation(Documentation(info="<html>
<p>The collision system reads the motion of the shell in world axes. Return the resultant force and the moment about the supplied origin in <code>wrench</code>, with force first.</p>
<p>Connect to <a href=\"modelica://Rumoca.Simulation.Robotics.ShellPort\">ShellPort</a>.</p>
</html>"));
  end ShellSlot;

  connector ObstacleBoxesPort "An entity's oriented collision boxes and their velocities, ENU"
    extends Core.PartialComponent(version=3);
    parameter Integer nBoxes(min=0)=0 "Number of oriented boxes supplied by this entity";
    output Real boxes[nBoxes,7] "Center, half extents and yaw of each box";
    output Real velocities[nBoxes,3] "East, north and up velocity of each box in metres per second";
    annotation(Documentation(info="<html><p>Publish oriented boxes for collision queries. Each row of <code>boxes</code> contains the centre, three half extents and yaw. The corresponding row of <code>velocities</code> describes the motion of that box in east, north and up coordinates.</p></html>"));
  end ObstacleBoxesPort;

  connector ObstacleBoxesSlot "Collision system side of oriented obstacle boxes"
    extends Core.PartialComponent(version=3);
    parameter Integer nBoxes(min=0)=0;
    input Real boxes[nBoxes,7];
    input Real velocities[nBoxes,3];
    annotation(Documentation(info="<html>
<p>The collision system reads one row per oriented box. Use the matching velocity row to calculate motion relative to the box at contact. The port and slot must agree on <code>nBoxes</code>.</p>
<p>Connect to <a href=\"modelica://Rumoca.Simulation.Robotics.ObstacleBoxesPort\">ObstacleBoxesPort</a>.</p>
</html>"));
  end ObstacleBoxesSlot;

  connector CollidablePort "Entity side of the Collidable Component (v1: one sphere per entity)"
    extends Core.PartialComponent(version=1);
    parameter Integer maxContacts(min=0)=0 "Contact rows the System returns (one per other body)";
    output Real sphere[4] "Collision sphere {e, n, u, radius} [m]";
    input Integer nContacts(min=0) "Valid contact rows; rows past it are masked and must not be read";
    input Real contacts[maxContacts,7]
      "Rows {point e, n, u; unit normal from the other body toward this one; gap} [m]; a negative gap is penetration";
    annotation(Documentation(info="<html><p>Supply a sphere centre and radius in metres. Read only the first <code>nContacts</code> contact rows. Each row gives the contact point, the normal toward this body and the signed gap. A negative gap indicates penetration.</p></html>"));
  end CollidablePort;
  connector CollidableSlot "System side of the Collidable Component"
    extends Core.PartialComponent(version=1);
    parameter Integer maxContacts(min=0)=0;
    input Real sphere[4];
    output Integer nContacts(min=0);
    output Real contacts[maxContacts,7];
    annotation(Documentation(info="<html>
<p>The collision system receives a sphere and returns up to <code>maxContacts</code> rows. Set <code>nContacts</code> to the number of valid rows. Point each normal toward the body that owns this sphere.</p>
<p>Connect to <a href=\"modelica://Rumoca.Simulation.Robotics.CollidablePort\">CollidablePort</a>.</p>
</html>"));
  end CollidableSlot;

  package Fields "The Earth fields' sentinels: what a world leaves when it lacks a field"
    function StillWater "No orbital motion in a current field without waves"
      extends Core.Fields.VectorField;
    algorithm
      v := zeros(3);
    end StillWater;
    function NoWater "Sentinel: this world provides no water field"
      extends Core.Fields.VectorField;
    algorithm
      assert(false, "this world provides no water field");
      v := zeros(3);
    end NoWater;
    function NoAir "Sentinel: this world provides no air field"
      extends Core.Fields.VectorField;
    algorithm
      assert(false, "this world provides no air field");
      v := zeros(3);
    end NoAir;
    function NoSurface "Sentinel: this world provides no water surface"
      extends Core.Fields.ScalarField;
    algorithm
      assert(false, "this world provides no water surface");
      value := 0;
    end NoSurface;
    function NoSurfaceGroup "Sentinel for a missing free-surface provider"
      extends Core.Fields.ScalarSamples;
    algorithm
      assert(false,"This world provides no grouped water surface");
      values:=zeros(size(points,1));
    end NoSurfaceGroup;
    function NoTerrain "Sentinel: this world provides no terrain"
      extends Core.Fields.ScalarField;
    algorithm
      assert(false, "this world provides no terrain");
      value := 0;
    end NoTerrain;
    function NoTerrainSamples "No shared terrain grid in this world"
      extends Core.Fields.ScalarSamples;
    algorithm
      assert(false, "this world provides no terrain batch");
      values:=zeros(size(points,1));
    end NoTerrainSamples;
    partial function SurfaceClear "True certifies the default upward normal and unit clearance throughout the sphere"
      input Real origin[3],radius;
      input Real t(unit="s");
      input Real data[:];
      output Boolean clear;
    end SurfaceClear;
    partial function SurfaceSamples "Closest terrain at each site in a bounded patch"
      input Real points[:,3] "World coordinates";
      input Real origin[3],radius "Sphere enclosing all sites";
      input Real t(unit="s");
      input Real data[:];
      output Real surface[size(points,1),4] "Unit normal and signed gap for each point";
    end SurfaceSamples;
    partial function RaySamples "First terrain hit from a shared ENU origin along each unit vector"
      input Real origin[3],directions[:,3],limit,groundHeight;
      output Real hit[size(directions,1)] "Distance in metres, greater than limit on a miss";
    end RaySamples;
    function QuerySurface "Unknown terrain requires the complete query"
      extends SurfaceClear;
    algorithm
      clear:=false;
    end QuerySurface;
    function NoSurfaceSamples "No exact surface normal provider in this world"
      extends SurfaceSamples;
    algorithm
      assert(false,"This world does not supply terrain normals");
      surface:=zeros(size(points,1),4);
    end NoSurfaceSamples;
    function PlanarRays "Local horizontal plane for worlds without a terrain ray query"
      extends RaySamples;
    algorithm
      hit:=fill(limit+1,size(directions,1));
      for i in 1:size(directions,1) loop
        if directions[i,3]< -1e-10 and origin[3]>=groundHeight then
          hit[i]:=(groundHeight-origin[3])/directions[i,3];
        end if;
      end for;
    end PlanarRays;
    annotation(Documentation(info="<html>
<p>The default functions make unavailable world services explicit. For example, the missing
water provider raises an assertion. Choose a still-water function when the intended velocity
is zero. See <a href=\"modelica://Rumoca.Simulation.Examples.DrifterOnLand\">DrifterOnLand</a>
for the difference.</p>
</html>"));
  end Fields;

  model EarthWorld "A world with air, water, a water surface, terrain and gravity; each field a sentinel until redeclared"
    extends Core.World;
    parameter Rumoca.Weather.Site site "Observer and sky defaults, evaluated separately from the solver";
    parameter Real windENU[3](each unit="m/s")={site.east,site.north,0};
    input Real focus[3](each unit="m")=zeros(3) "Centre of local fields in the shared ENU frame";
    input Real seaState(min=0,max=1)=.45 "Normalized wave excitation for spectral water providers";
    input Real weatherWind[3](each unit="m/s")=windENU "Mean wind from the simulation weather timeline";
    replaceable model Sky = Rumoca.Weather.LocalSky "Time and orientation of the shared stellar atlas";
    replaceable model Weather = Rumoca.Weather.Sample "Meteorology sampled at the display rate";
    parameter Modelica.Units.SI.Position altitudeDatum=0 "Height of the local ENU origin above mean sea level";
    replaceable function water = Fields.NoWater constrainedby Core.Fields.VectorField "Water velocity, ENU [m/s]";
    replaceable function orbital = Fields.StillWater constrainedby Core.Fields.VectorField "Wave contribution to water velocity, ENU [m/s]";
    replaceable function air = Fields.NoAir constrainedby Core.Fields.VectorField "Air velocity, ENU [m/s]";
    replaceable function surface = Fields.NoSurface constrainedby Core.Fields.ScalarField "Free-surface height [m]";
    replaceable function surfaceSamples=Fields.NoSurfaceGroup constrainedby Core.Fields.ScalarSamples
      "Free-surface heights in one snapshot";
    final parameter Integer nTerrainData=if collision.terrainUsesData then nData else 0;
    Real terrainData[nTerrainData]=if collision.terrainUsesData then data else zeros(0)
      "Field snapshot for terrain queries, empty for an independent survey";
    replaceable function terrain = Fields.NoTerrain constrainedby Core.Fields.ScalarField "Terrain or bed height [m]";
    replaceable function terrainRays = Fields.PlanarRays constrainedby Fields.RaySamples;
    replaceable function terrainSamples = Fields.NoTerrainSamples constrainedby Core.Fields.ScalarSamples "Optional terrain data for a group of samples";
    replaceable function surfaceClear = Fields.QuerySurface constrainedby Fields.SurfaceClear;
    replaceable function terrainSurface = Fields.NoSurfaceSamples constrainedby Fields.SurfaceSamples;
    parameter Modelica.Units.SI.Acceleration g = 9.80665;
    replaceable model CollisionSystem = Rumoca.Simulation.Systems.Collision
      constrainedby Rumoca.Simulation.Systems.Collision;
    CollisionSystem collision(final nBoxes=nObstacles,final boxes=obstacles);
    ShellSlot contactFrames[collision.nBodies] "World boundary for body and link contact";
    parameter Integer sceneryPageSize(min=0)=0 "Largest local set of additional fixed boxes streamed by a host";
    parameter Integer nObstacles(min=0) = 0 "Static solid boxes the world exposes";
    parameter Real obstacles[nObstacles,7] = zeros(nObstacles,7)
      "Static solid boxes, one Collision box row each: centre and half extents [m], then yaw about up [rad]";
  equation
    connect(contactFrames,collision.frames);
    annotation(__rumoca(ECS="world"),
      Documentation(info="<html>
<p>Supply the fields requested by the scenario. An entity that reads water velocity needs an
explicit provider even when the intended current is zero. Compare
<a href=\"modelica://Rumoca.Simulation.Examples.CurrentWorld\">CurrentWorld</a> and
<a href=\"modelica://Rumoca.Simulation.Examples.DrifterOnLand\">DrifterOnLand</a>.</p>
</html>"));
  end EarthWorld;

  partial model LandWorld "Dry land with ambient air in the first three field channels"
    extends EarthWorld(nData=3,redeclare function air=ambient);
    function ambient
      extends Core.Fields.VectorField;
    algorithm
      v := data[1:3];
    end ambient;
  equation
    data[1:3]=weatherWind;
  end LandWorld;

  annotation(Documentation(info="<html>
<p>Use east, north and up for world coordinates and forward, left and up for body axes. A
world provides fields such as terrain height or water velocity to the entities and systems
that request them. Check which fields your example needs before selecting a world.</p>
</html>"));
end Robotics;
