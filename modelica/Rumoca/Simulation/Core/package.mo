within Rumoca.Simulation;
package Core "The domain-neutral ECS core: identity, Rendered, Commanded, a bare World and the Render System"
  extends Modelica.Icons.Package;

  record Pose "A position and orientation in the world's display frame"
    Real r[3] "Position in the display frame (for an Earth world, ENU metres)";
    Real q[4] "Unit quaternion, scalar first, rotating the body's display axes into the display frame";
  end Pose;

  partial connector PartialComponent "Marker: one half of an ECS Component's connector pair; the connector's own name says which Component"
    constant Integer version "Changes when the members change";
  end PartialComponent;

  connector RenderedPort "Entity side of the Rendered Component: what the world draws"
    extends PartialComponent(version=2);
    parameter Integer maxLinks(min=0)=0 "Capacity of the link-pose rows";
    output Integer id "The entity's id";
    output Integer meshId "Index into the world manifest's meshes list; 0 draws a placeholder";
    output Pose pose "Root pose";
    output Integer nLinks(min=0) "Active link-pose rows (the rest are masked)";
    output Real linkPose[maxLinks,7] "Per-link pose rows {r1,r2,r3,qw,qx,qy,qz}";
  end RenderedPort;

  connector RenderedSlot "System side of the Rendered Component"
    extends PartialComponent(version=2);
    parameter Integer maxLinks(min=0)=0 "Capacity of the link-pose rows";
    input Integer id;
    input Integer meshId;
    input Pose pose;
    input Integer nLinks(min=0);
    input Real linkPose[maxLinks,7];
  end RenderedSlot;

  connector CommandedPort "Source side of the Commanded Component: a controller, a bridge or the GUI"
    extends PartialComponent(version=1);
    parameter Integer n(min=0)=0 "Number of commands";
    output Real u[n] "Commands, in the order and units the entity documents";
  end CommandedPort;

  connector CommandedSlot "Entity side of the Commanded Component"
    extends PartialComponent(version=1);
    parameter Integer n(min=0)=0 "Number of commands";
    input Real u[n];
  end CommandedSlot;

  partial model Entity "Anything placed in a world: a stable id and what the world draws"
    parameter Integer id(min=0) = 0 "Unique per scenario; the master's entity id (0 for a lone entity)";
    parameter Integer meshId(min=0) = 0 "Index into the world manifest's meshes list; 0 draws a placeholder";
    RenderedPort rendered "Every entity is drawn";
  equation
    rendered.id = id;
    rendered.meshId = meshId;
  end Entity;

  package Fields "Field function interfaces: a value at a position and time, given the world's data"
    partial function VectorField "A field vector at a position and time, given the world's data"
      input Real r[3] "Position, in the world's own coordinates";
      input Real t(unit="s");
      input Real data[:] "The world's parameters and state, in the world's own layout";
      output Real v[3];
    end VectorField;
    function Still "Zero velocity in the world frame"
      extends VectorField;
    algorithm
      v := zeros(3);
    end Still;
    partial function ScalarField "A field scalar at a position and time, given the world's data"
      input Real r[3] "Position, in the world's own coordinates";
      input Real t(unit="s");
      input Real data[:] "The world's parameters and state, in the world's own layout";
      output Real value;
    end ScalarField;
  end Fields;

  model World "The bare world: the data its fields read, and nothing physical"
    parameter Integer nData(min=0) = 0 "Length of data";
    Real data[nData] "Parameters and state the world's field functions read; the world sets it";
    annotation(Documentation(info="<html><p>A world assumes no physics: no frame, no gravity, no air or water. Extend it
with the field functions your world has (a metric, a potential, a current), each taking <code>(r, t, data)</code>,
and set <code>data</code> to whatever they read. Entities reach it through <code>outer</code> and call its fields
where they need them.</p></html>"));
  end World;

end Core;
