within Rumoca.Simulation;
package Interfaces "Entity, Component connectors and their shared types (roadmap P1a)"
  extends Modelica.Icons.InterfacesPackage;

  record Pose "Position and attitude of a body in the world's ENU frame"
    Modelica.Units.SI.Position r[3] "East, north, up";
    Real q[4] "Unit quaternion, scalar first, rotating the body frame (forward, left, up) into ENU";
  end Pose;

  partial connector PartialComponent "Marker: one half of an ECS Component's connector pair"
    constant String kind "Component name, e.g. \"Rendered\"";
    constant Integer version "Changes when the members change";
  end PartialComponent;

  connector RenderedPort "Entity side of the Rendered Component: what the world draws"
    extends PartialComponent(kind="Rendered", version=1);
    parameter Integer maxLinks(min=0)=0 "Capacity of the link-pose rows";
    output Pose pose "Root pose";
    output Integer nLinks(min=0) "Active link-pose rows (the rest are masked)";
    output Real linkPose[maxLinks,7] "Per-link pose rows {e,n,u,qw,qx,qy,qz}";
  end RenderedPort;

  connector RenderedSlot "System side of the Rendered Component"
    extends PartialComponent(kind="Rendered", version=1);
    parameter Integer maxLinks(min=0)=0 "Capacity of the link-pose rows";
    input Pose pose;
    input Integer nLinks(min=0);
    input Real linkPose[maxLinks,7];
  end RenderedSlot;

  connector CommandedPort "Source side of the Commanded Component: a controller, a SITL bridge or the GUI"
    extends PartialComponent(kind="Commanded", version=1);
    parameter Integer n(min=0)=0 "Number of commands";
    output Real u[n] "Commands, in the order and units the entity documents";
  end CommandedPort;

  connector CommandedSlot "Entity side of the Commanded Component"
    extends PartialComponent(kind="Commanded", version=1);
    parameter Integer n(min=0)=0 "Number of commands";
    input Real u[n];
  end CommandedSlot;

  connector SensedPort "Entity side of the Sensed Component: the sensor's pose out, its ground truth in"
    extends PartialComponent(kind="Sensed", version=1);
    parameter Integer nTruth(min=0)=0 "Ground-truth values the System returns";
    output Pose pose "Sensor pose";
    input Real truth[nTruth] "Ground truth for this sensor, in the order and units the System documents";
  end SensedPort;

  connector SensedSlot "System side of the Sensed Component"
    extends PartialComponent(kind="Sensed", version=1);
    parameter Integer nTruth(min=0)=0;
    input Pose pose;
    output Real truth[nTruth];
  end SensedSlot;

  connector CollidablePort "Entity side of the Collidable Component (v1: one sphere per entity)"
    extends PartialComponent(kind="Collidable", version=1);
    parameter Integer maxContacts(min=0)=0 "Contact rows the System returns (one per other body)";
    output Real sphere[4] "Collision sphere {e, n, u, radius} [m]";
    input Integer nContacts(min=0) "Valid contact rows; rows past it are masked and must not be read";
    input Real contacts[maxContacts,7]
      "Rows {point e, n, u; unit normal from the other body toward this one; gap} [m]; a negative gap is penetration";
  end CollidablePort;

  connector CollidableSlot "System side of the Collidable Component"
    extends PartialComponent(kind="Collidable", version=1);
    parameter Integer maxContacts(min=0)=0;
    input Real sphere[4];
    output Integer nContacts(min=0);
    output Real contacts[maxContacts,7];
  end CollidableSlot;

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

  partial model Entity "Anything placed in a world: a stable id and a rendered pose"
    parameter Integer id(min=0) = 0 "Unique per scenario; the master's entity id (0 for a lone entity)";
    RenderedPort rendered "Every entity is rendered";
  protected
    Real quaternionNorm = rendered.pose.q*rendered.pose.q;
  equation
    assert(abs(quaternionNorm - 1) < 1e-9, "entity " + String(id) + ": pose quaternion is not a unit quaternion");
  end Entity;

  partial model MountedEntity "An entity carried by a parent entity at a fixed offset (the Mountable Component)"
    extends Entity;
    parameter Modelica.Units.SI.Position offset[3] = zeros(3)
      "Mount point in the parent's body frame (forward, left, up)";
    parameter Real offsetRotation[4] = {1, 0, 0, 0}
      "Unit quaternion, scalar first, rotating this entity's body frame into the parent's";
    RenderedSlot mount "Connect the parent's rendered port here";
  equation
    // The pose is the parent's composed with the mount: no state of its own, so a chain
    // of mounts is acyclic by construction (a cycle is an algebraic loop).
    rendered.pose.r = mount.pose.r + Rumoca.LieGroups.SO3.Quat.rotate(mount.pose.q, offset);
    rendered.pose.q = Rumoca.LieGroups.SO3.Quat.product(mount.pose.q, offsetRotation);
  end MountedEntity;
end Interfaces;
