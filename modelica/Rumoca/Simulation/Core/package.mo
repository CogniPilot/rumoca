within Rumoca.Simulation;
package Core "The domain-neutral ECS core: identity, Rendered, Commanded, a bare World and the Render System"
  extends Modelica.Icons.Package;

  record Pose "A position and orientation in the world's display frame"
    Real r[3] "Position in the display frame (for an Earth world, ENU metres)";
    Real q[4] "Unit quaternion, scalar first, rotating the body's display axes into the display frame";
    annotation(Documentation(info="<html>
<p>The three components of r use the world’s display coordinates. In an Earth world they give
east, north and up in metres. The four components of q form a unit quaternion in scalar-first
order. The identity rotation is {1,0,0,0}.</p>
</html>"));
  end Pose;

  partial connector PartialComponent "Marker: one half of an ECS Component's connector pair; the connector's own name says which Component"
    constant Integer version "Changes when the members change";
    annotation(__rumoca(ECS="component"),
      Documentation(info="<html>
<p>Each port and its matching slot share a component revision. The revision describes the
connector layout so both sides can agree on fields and dimensions before exchanging data.</p>
</html>"));
  end PartialComponent;

  connector RenderedPort "Entity side of the Rendered Component: what the world draws"
    extends PartialComponent(version=2);
    parameter Integer maxLinks(min=0)=0 "Capacity of the link-pose rows";
    output Integer id "The entity's id";
    output Integer meshId "Index into the world manifest's meshes list; 0 draws a placeholder";
    output Pose pose "Root pose";
    output Integer nLinks(min=0) "Active link-pose rows (the rest are masked)";
    output Real linkPose[maxLinks,7] "Per-link pose rows {r1,r2,r3,qw,qx,qy,qz}";
    annotation(Documentation(info="<html><p>The entity publishes its root pose and mesh identifier in the world display frame. A renderer uses the first <code>nLinks</code> rows of <code>linkPose</code> for articulated parts. Each row holds a position followed by a scalar-first quaternion.</p></html>"));
  end RenderedPort;

  connector RenderedSlot "System side of the Rendered Component"
    extends PartialComponent(version=2);
    parameter Integer maxLinks(min=0)=0 "Capacity of the link-pose rows";
    input Integer id;
    input Integer meshId;
    input Pose pose;
    input Integer nLinks(min=0);
    input Real linkPose[maxLinks,7];
    annotation(Documentation(info="<html>
<p>Use one slot per entity in the render system. Match <code>maxLinks</code> to the port capacity and read only the first <code>nLinks</code> rows. The root pose and each active link pose are expressed in the world display frame.</p>
<p>Connect to <a href=\"modelica://Rumoca.Simulation.Core.RenderedPort\">RenderedPort</a>.</p>
</html>"));
  end RenderedSlot;

  connector CommandedPort "Source side of the Commanded Component: a controller, a bridge or the GUI"
    extends PartialComponent(version=1);
    parameter Integer n(min=0)=0 "Number of commands";
    output Real u[n] "Commands, in the order and units the entity documents";
    annotation(Documentation(info="<html><p>Connect a controller or GUI to the entity’s command slot. Set <code>n</code> to the number of command channels and supply <code>u</code> in the order and units documented by the receiving entity.</p></html>"));
  end CommandedPort;

  connector CommandedSlot "Entity side of the Commanded Component"
    extends PartialComponent(version=1);
    parameter Integer n(min=0)=0 "Number of commands";
    input Real u[n];
    annotation(Documentation(info="<html>
<p>The receiving entity declares the order and units of the <code>n</code> commands in <code>u</code>. Connect one source with the same number of channels, such as a controller or the interactive GUI.</p>
<p>Connect to <a href=\"modelica://Rumoca.Simulation.Core.CommandedPort\">CommandedPort</a>.</p>
</html>"));
  end CommandedSlot;

  partial model Entity "Anything placed in a world: a stable id and what the world draws"
    parameter Integer id(min=0) = 0 "Unique per scenario; the master's entity id (0 for a lone entity)";
    parameter Integer meshId(min=0) = 0 "Index into the world manifest's meshes list; 0 draws a placeholder";
    RenderedPort rendered "Every entity is drawn";
  equation
    rendered.id = id;
    rendered.meshId = meshId;
    annotation(__rumoca(ECS="entity"));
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
    partial function ScalarSamples "One scalar per site at a shared time"
      input Real points[:,3] "Positions in the world's coordinates";
      input Real t(unit="s");
      input Real data[:];
      output Real values[size(points,1)];
    end ScalarSamples;
    annotation(Documentation(info="<html>
<p>These function interfaces let a world answer a field query at a position and time using its
own data. A scalar can represent terrain height and a vector can represent water velocity. See
<a href=\"modelica://Rumoca.Simulation.Examples.CurrentWorld.uniformCurrent\">uniformCurrent</a>
for a constant vector field.</p>
</html>"));
  end Fields;

  model World "The bare world: the data its fields read, and nothing physical"
    parameter Integer nData(min=0) = 0 "Length of data";
    Real data[nData] "Parameters and state the world's field functions read; the world sets it";
    annotation(Documentation(info="<html><p>A world assumes no physics: no frame, no gravity, no air or water. Extend it
with the field functions your world has (a metric, a potential, a current), each taking <code>(r, t, data)</code>,
and set <code>data</code> to whatever they read. Entities reach it through <code>outer</code> and call its fields
where they need them.</p></html>"));
  end World;

  annotation(Documentation(info="<html>
<p>An entity publishes data through a port. A system receives it through a slot with a
matching layout. Start with
<a href=\"modelica://Rumoca.Simulation.Examples.TwoBuoys\">TwoBuoys</a> to follow a position
and quaternion from each entity to a common rendering system.</p>
</html>"));
end Core;
