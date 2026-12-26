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
  end Body;

  partial model MountedEntity "An entity carried by a parent entity at a fixed offset (the Mountable Component)"
    extends Body;
    parameter Modelica.Units.SI.Position offset[3] = zeros(3)
      "Mount point in the parent's body frame (forward, left, up)";
    parameter Real offsetRotation[4] = {1, 0, 0, 0}
      "Unit quaternion, scalar first, rotating this entity's body frame into the parent's";
    Core.RenderedSlot mount "Connect the parent's rendered port here";
  equation
    // The pose is the parent's composed with the mount: no state of its own, so a chain
    // of mounts is acyclic by construction (a cycle is an algebraic loop).
    rendered.pose.r = mount.pose.r + Rumoca.LieGroups.SO3.Quat.rotate(mount.pose.q, offset);
    rendered.pose.q = Rumoca.LieGroups.SO3.Quat.product(mount.pose.q, offsetRotation);
  end MountedEntity;

  connector SensedPort "Entity side of the Sensed Component: the sensor's pose out, its ground truth in"
    extends Core.PartialComponent(version=1);
    parameter Integer nTruth(min=0)=0 "Ground-truth values the System returns";
    output Core.Pose pose "Sensor pose";
    input Real truth[nTruth] "Ground truth for this sensor, in the order and units the System documents";
  end SensedPort;
  connector SensedSlot "System side of the Sensed Component"
    extends Core.PartialComponent(version=1);
    parameter Integer nTruth(min=0)=0;
    input Core.Pose pose;
    output Real truth[nTruth];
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
  end ShellPort;
  connector ShellSlot "Collision system side of a shell"
    extends Core.PartialComponent(version=1);
    input Real position[3](each unit="m"),rotation[3,3];
    input Real velocity[3](each unit="m/s"),spin[3](each unit="rad/s");
    output Real wrench[6];
  end ShellSlot;

  connector ObstacleBoxesPort "An entity's oriented collision boxes and their velocities, ENU"
    extends Core.PartialComponent(version=2);
    parameter Integer nBoxes(min=0)=0;
    output Real boxes[nBoxes,7] "Center, half extents and yaw of each box";
    output Real velocities[nBoxes,3];
    output Real planarBounds[2,2] "Lower and upper east/north bounds containing every box";
  end ObstacleBoxesPort;

  connector ObstacleBoxesSlot "Collision system side of oriented obstacle boxes"
    extends Core.PartialComponent(version=2);
    parameter Integer nBoxes(min=0)=0;
    input Real boxes[nBoxes,7];
    input Real velocities[nBoxes,3];
    input Real planarBounds[2,2];
  end ObstacleBoxesSlot;

  connector CollidablePort "Entity side of the Collidable Component (v1: one sphere per entity)"
    extends Core.PartialComponent(version=1);
    parameter Integer maxContacts(min=0)=0 "Contact rows the System returns (one per other body)";
    output Real sphere[4] "Collision sphere {e, n, u, radius} [m]";
    input Integer nContacts(min=0) "Valid contact rows; rows past it are masked and must not be read";
    input Real contacts[maxContacts,7]
      "Rows {point e, n, u; unit normal from the other body toward this one; gap} [m]; a negative gap is penetration";
  end CollidablePort;
  connector CollidableSlot "System side of the Collidable Component"
    extends Core.PartialComponent(version=1);
    parameter Integer maxContacts(min=0)=0;
    input Real sphere[4];
    output Integer nContacts(min=0);
    output Real contacts[maxContacts,7];
  end CollidableSlot;

  package Fields "The Earth fields' sentinels: what a world leaves when it lacks a field"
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
    function NoTerrain "Sentinel: this world provides no terrain"
      extends Core.Fields.ScalarField;
    algorithm
      assert(false, "this world provides no terrain");
      value := 0;
    end NoTerrain;
  end Fields;

  model EarthWorld "A world with air, water, a water surface, terrain and gravity; each field a sentinel until redeclared"
    extends Core.World;
    parameter Modelica.Units.SI.Position altitudeDatum=0 "Height of the local ENU origin above mean sea level";
    replaceable function water = Fields.NoWater constrainedby Core.Fields.VectorField "Water velocity, ENU [m/s]";
    replaceable function air = Fields.NoAir constrainedby Core.Fields.VectorField "Air velocity, ENU [m/s]";
    replaceable function surface = Fields.NoSurface constrainedby Core.Fields.ScalarField "Free-surface height [m]";
    replaceable function terrain = Fields.NoTerrain constrainedby Core.Fields.ScalarField "Terrain or bed height [m]";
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
  end EarthWorld;

end Robotics;
