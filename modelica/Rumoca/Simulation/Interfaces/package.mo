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

  partial model Entity "Anything placed in a world: a stable id and a rendered pose"
    parameter Integer id(min=0) = 0 "Unique per scenario; the master's entity id (0 for a lone entity)";
    RenderedPort rendered "Every entity is rendered";
  protected
    Real quaternionNorm = rendered.pose.q*rendered.pose.q;
  equation
    assert(abs(quaternionNorm - 1) < 1e-9, "entity " + String(id) + ": pose quaternion is not a unit quaternion");
  end Entity;
end Interfaces;
