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

  connector ShellPort "Entity kinematics and resultant contact load, ENU"
    extends Core.PartialComponent(version=1);
    output Real position[3],rotation[3,3],velocity[3],spin[3];
    input Real wrench[6];
  end ShellPort;
  connector ShellSlot "Collision system side of a shell"
    extends Core.PartialComponent(version=1);
    input Real position[3],rotation[3,3],velocity[3],spin[3];
    output Real wrench[6];
  end ShellSlot;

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
    replaceable function water = Fields.NoWater constrainedby Core.Fields.VectorField "Water velocity, ENU [m/s]";
    replaceable function air = Fields.NoAir constrainedby Core.Fields.VectorField "Air velocity, ENU [m/s]";
    replaceable function surface = Fields.NoSurface constrainedby Core.Fields.ScalarField "Free-surface height [m]";
    replaceable function terrain = Fields.NoTerrain constrainedby Core.Fields.ScalarField "Terrain or bed height [m]";
    parameter Modelica.Units.SI.Acceleration g = 9.80665;
    parameter Integer nObstacles(min=0) = 0 "Static solid boxes the world exposes";
    parameter Real obstacles[nObstacles,7] = zeros(nObstacles,7)
      "Static solid boxes, one Collision box row each: centre and half extents [m], then yaw about up [rad]";
  end EarthWorld;

  package Systems "Earth-bound Systems"
    extends Modelica.Icons.Package;
    model Altimetry "Height above the world's terrain for every Sensed altimeter"
      parameter Integer nSensors(min=0)=0;
      SensedSlot sensors[nSensors](each nTruth=1) "truth[1]: height above terrain [m]";
      outer EarthWorld world;
    equation
      for i in 1:nSensors loop
        sensors[i].truth[1] = sensors[i].pose.r[3] - world.terrain(sensors[i].pose.r, time, world.data);
      end for;
    end Altimetry;
    function sphereContact "Contact row of sphere a against sphere b"
      input Real a[4] "{e, n, u, radius}";
      input Real b[4];
      output Real row[7] "{point on b's surface; unit normal from b toward a; gap}";
    protected
      Real d[3], dist, normal[3];
    algorithm
      d := a[1:3] - b[1:3];
      dist := sqrt(d*d);
      normal := d/max(dist, 1e-12);
      row := cat(1, b[1:3] + b[4]*normal, normal, {dist - a[4] - b[4]});
    end sphereContact;
    model Collision "Pairwise sphere contacts among every Collidable entity"
      parameter Integer nEntities(min=0)=0;
      CollidableSlot bodies[nEntities](each maxContacts=max(nEntities - 1, 0))
        "Row k of entity i is its contact with entity k, skipping itself";
    equation
      for i in 1:nEntities loop
        bodies[i].nContacts = nEntities - 1;
        for k in 1:nEntities - 1 loop
          bodies[i].contacts[k, :] = sphereContact(bodies[i].sphere, bodies[k + (if k >= i then 1 else 0)].sphere);
        end for;
      end for;
    end Collision;
  end Systems;
end Robotics;
