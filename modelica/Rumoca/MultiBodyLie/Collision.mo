within Rumoca.MultiBodyLie;
package Collision "Collision shapes, the scene tables and contact points between shapes"
  extends Rumoca.Collision;
  import Geometry = Rumoca.Collision;
  function boxBoxSupport "Compatibility entry point for the oriented-box support query"
    input Real center[3],half[3],axes[3,3],plate[3],extent[3],plateAxes[3,3];
    input Real contactMargin(unit="m")=.003 "Return early above this separation";
    output Real hit[7] "Axis gap, B-to-A normal, and witness on A";
  algorithm
    hit:=Geometry.orientedBoxSupport(center,half,axes,plate,extent,plateAxes,contactMargin);
  end boxBoxSupport;

  // The top-level package owns the geometric queries and their witness points.
  // This package applies those witnesses to multibody frames using contact materials.
  //
  // A scene is explicit tables of fixed size. A body lists its collision shapes, the world lists its
  // static shapes, the materials are rows of one table, and which groups may collide is one Boolean
  // matrix. Nothing registers itself while the model runs.
  //
  // A table of shapes is a set of arrays with one row per shape (kind, origin, rotation, size,
  // material, group), not an array of records: the tables are plain tensors all the way to the
  // functions that read them.
  //
  // maxPoints gives an upper bound on the number of points for each kind pair. Zero marks an
  // unsupported pair. finitePairWrenches uses a manifold for boxes and a single shapePair witness
  // for other supported finite pairs. Plane contacts are sampled against fixed world planes.
  // An enabled pair without geometry raises an assertion.
  //
  // Where two centres coincide the line between them gives no normal. Two spheres then take the
  // world z axis by convention. A capsule has an axis, so a point on its centreline takes a normal
  // across that axis (perpendicular), and two capsules whose centrelines meet take the normal across
  // both; the witness points then lie on the surfaces, as everywhere else.
  //
  // pairMaterial's rule (mean of the law's parameters, larger friction) is this library's choice. It is
  // modelled on MuJoCo's default mixing, as an analogy: no matched physics follows from it.
  //
  // The geometry functions are plain functions of the current poses. Branches inside a function create
  // no events, so geometry never stops the integrator. A contact becomes active through the clamp in
  // the force law, not through a discrete decision.
  //
  // One function, contactForce, owns the force law for every pair of kinds. It is the law of
  // MultiBodyLie.Contact.groundWrench written for an arbitrary unit normal. A contact point keeps its
  // witness points relative to the origins of the frames that own the two shapes, as groundWrench
  // does: that is what a wrench about the frame origin needs, and small offsets are then not added to
  // large positions (digits a caller's inputs have already lost are not recovered). With the ground plane (point {0, 0, 0}, normal {0, 0, 1}) the tests compare
  // planeSphere and contactForce with groundWrench for exact numerical equality on fixed poses and
  // velocities. That is a result for those inputs, not a promise for every input: the gap is summed here as
  // origin + (arm - radius) and in groundWrench's clear test as (origin + arm) - radius, so a point
  // within rounding of the clear margin can be cut off by one and not by the other.
  //
  // For plane contacts a shape is sampled by spheres: a sphere by itself, a capsule by the two spheres
  // at the ends of its segment, and a box by eight corner points of radius zero. The smallest signed
  // gap of the shape to the plane is the smallest gap of its samples, and each sample receives the full
  // point law independently. For a box this is corner sampling, not a model of pressure over a face.
  // planeSpheres owns the samples and planeSphere is the one geometry function of all the plane pairs.
  //
  // The material of a contact is pairMaterial of the materials of its two shapes: the mean of their
  // law parameters and the larger friction coefficient. The mean is taken so that two shapes of one
  // material have exactly that material, for every finite value.
  //
  // sceneWrench is the shapes of a body against the planes of the world. bodiesWrench is the shapes of
  // one body against the shapes of another. The models that apply them to multibody frames, with the
  // scene they share, are in Simulation.Robotics: Scene, BodyShapes, BodyPair and WorldContacts.
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.MultiBodyLie.Collision.boxBoxSupport\">boxBoxSupport</a>
forwards the box query to
<a href=\"modelica://Rumoca.Collision.orientedBoxSupport\">orientedBoxSupport</a>. The
seven results are a signed axis gap, the three components of the normal from B to A,
and a point on A. The default early exit for gaps above 0.003 m makes this a proximity
test. For multiple contact points see
<a href=\"modelica://Rumoca.Collision.BoxManifold\">BoxManifold</a>.</p>
</html>"));
end Collision;
