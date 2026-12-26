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
  // unsupported pair. The shared shapePair dispatch supplies one witness for finite pairs, and
  // pairWrenches returns the balanced wrenches. Plane contacts are sampled against fixed world
  // planes. An enabled pair without geometry raises an assertion.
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
  // sceneWrench (model BodyShapes) is the shapes of a body against the planes
  // of the world. bodiesWrench (model BodyPair) is the shapes of one body against the shapes of
  // another; which pairs of bodies can touch is stated by the BodyPair instances of a model, one per
  // pair. WorldContacts builds both kinds of pair across an entire fixed scene.

  model Scene "Standalone collision environment with a default ground plane"
    extends Rumoca.Simulation.Robotics.ContactScene(nStatic=1);
  end Scene;


  model BodyShapes "One frame's collision geometry and reaction at the frame origin"
    import Robotics=Rumoca.Simulation.Robotics;
    extends Robotics.ShapeBatch;
    parameter Integer entity(min=0)=0 "Owning entity, zero when unspecified";
    parameter Integer link(min=0)=0 "Link index, zero for the root";
    parameter Robotics.Motion motion=Robotics.Motion.Dynamic;
    parameter Boolean useWorldContacts=false annotation(Evaluate=true);
    input Real worldLoad[6]=zeros(6) "Assembled ENU force and moment at frame_a";
    input Real v0[3](each unit = "m/s") "Velocity of the frame_a origin, world frame";
    outer Scene scene "The scene whose static shapes, materials and groups this body collides with";
    Interfaces.Frame_a frame_a;
    Forces.WorldForceAndTorque wrench(resolveInFrame = Types.ResolveInFrameB.world, animation = false);
    Real f[3](each unit = "N") "Total contact force, world frame";
    Real tau[3](each unit = "N.m") "Total contact torque about the frame_a origin, world frame";
  initial equation
    if not useWorldContacts then
      for i in 1:n loop
        assert(material[i] <= scene.nMaterials, "A body shape names a material row the scene does not have");
        assert(group[i] <= scene.nGroups, "A body shape names a collision group the scene does not have");
      end for;
    end if;
  equation
    connect(frame_a, wrench.frame_b);
    if useWorldContacts then
      f=worldLoad[1:3];
      tau=worldLoad[4:6];
    elseif motion==Robotics.Motion.Dynamic then
      (f, tau) = sceneWrench(frame_a.r_0, frame_a.R.T, frame_a.R.w, v0, kind, r, T, size, material, group,
        scene.staticKind, scene.staticR, scene.staticT, scene.staticMaterial, scene.staticGroup,
        scene.k, scene.d, scene.mu, scene.eps, scene.v_eps, scene.collides);
    else
      f=zeros(3);
      tau=zeros(3);
    end if;
    wrench.force = f;
    wrench.torque = tau;
  end BodyShapes;

  model BodyPair "Collision shapes of one rigid body against those of another: balanced forces and torques at frame_a and frame_b"
    parameter Integer nA(min = 0) "Number of shapes of the body at frame_a";
    parameter ShapeKind kindA[nA] = fill(ShapeKind.Sphere, nA) "Kind of each shape";
    parameter Real rA[nA, 3](each unit = "m") = zeros(nA, 3) "Origin of each shape, resolved in frame_a";
    parameter Real TA[nA, 3, 3] = {identity(3) for i in 1:nA} "Rotation from frame_a to each shape's frame";
    parameter Real sizeA[nA, 3](each unit = "m") = zeros(nA, 3) "Dimensions of each shape; their meaning is given by the kind";
    parameter Integer materialA[nA](each min = 1) = ones(nA) "Material row of each shape in the scene's table";
    parameter Integer groupA[nA](each min = 1) = ones(nA) "Collision group of each shape";
    parameter Integer nB(min = 0) "Number of shapes of the body at frame_b";
    parameter ShapeKind kindB[nB] = fill(ShapeKind.Sphere, nB) "Kind of each shape";
    parameter Real rB[nB, 3](each unit = "m") = zeros(nB, 3) "Origin of each shape, resolved in frame_b";
    parameter Real TB[nB, 3, 3] = {identity(3) for i in 1:nB} "Rotation from frame_b to each shape's frame";
    parameter Real sizeB[nB, 3](each unit = "m") = zeros(nB, 3) "Dimensions of each shape; their meaning is given by the kind";
    parameter Integer materialB[nB](each min = 1) = ones(nB) "Material row of each shape in the scene's table";
    parameter Integer groupB[nB](each min = 1) = ones(nB) "Collision group of each shape";
    input Real v0A[3](each unit = "m/s") "Velocity of the frame_a origin, world frame";
    input Real v0B[3](each unit = "m/s") "Velocity of the frame_b origin, world frame";
    outer Scene scene "The scene whose materials and groups the two bodies use";
    Interfaces.Frame_a frame_a;
    Interfaces.Frame_b frame_b;
    Forces.WorldForceAndTorque wrenchA(resolveInFrame = Types.ResolveInFrameB.world, animation = false);
    Forces.WorldForceAndTorque wrenchB(resolveInFrame = Types.ResolveInFrameB.world, animation = false);
    Real fA[3](each unit = "N") "Total contact force on the body at frame_a, world frame";
    Real tauA[3](each unit = "N.m") "Total contact torque on it about the frame_a origin, world frame";
    Real fB[3](each unit = "N") "Total contact force on the body at frame_b, world frame";
    Real tauB[3](each unit = "N.m") "Total contact torque on it about the frame_b origin, world frame";
  initial equation
    for i in 1:nA loop
      assert(materialA[i] <= scene.nMaterials, "A body shape names a material row the scene does not have");
      assert(groupA[i] <= scene.nGroups, "A body shape names a collision group the scene does not have");
    end for;
    for i in 1:nB loop
      assert(materialB[i] <= scene.nMaterials, "A body shape names a material row the scene does not have");
      assert(groupB[i] <= scene.nGroups, "A body shape names a collision group the scene does not have");
    end for;
  equation
    connect(frame_a, wrenchA.frame_b);
    connect(frame_b, wrenchB.frame_b);
    (fA, tauA, fB, tauB) = bodiesWrench(frame_a.r_0, frame_a.R.T, frame_a.R.w, v0A, kindA, rA, TA, sizeA, materialA, groupA,
      frame_b.r_0, frame_b.R.T, frame_b.R.w, v0B, kindB, rB, TB, sizeB, materialB, groupB,
      scene.k, scene.d, scene.mu, scene.eps, scene.v_eps, scene.collides);
    wrenchA.force = fA;
    wrenchA.torque = tauA;
    wrenchB.force = fB;
    wrenchB.torque = tauB;
  end BodyPair;


  model WorldContacts "Apply one contact wrench per body or articulated link in a collision scene"
    extends Rumoca.Simulation.Robotics.FrameShapes(nBodies=1);
    outer Scene scene;
    Interfaces.Frame_a frames[nBodies];
    output Real force[nBodies,3](each unit="N");
    output Real torque[nBodies,3](each unit="N.m");
    output Real evaluatedPairs=contacts.evaluatedPairs;
  protected
    Forces.WorldForceAndTorque wrench[nBodies](each resolveInFrame=Types.ResolveInFrameB.world,each animation=false);
    Rumoca.Simulation.Systems.RigidContacts contacts(
      nBodies=nBodies,entity=entity,link=link,motion=motion,nShapes=nShapes,kind=kind,owner=owner,
      r=r,T=T,size=size,material=material,group=group,bodyPairs=bodyPairs,
      nStatic=scene.nStatic,staticEntity=scene.staticEntity,staticShape=scene.staticShape,
      staticKind=scene.staticKind,staticR=scene.staticR,staticT=scene.staticT,staticSize=scene.staticSize,
      staticMaterial=scene.staticMaterial,staticGroup=scene.staticGroup,
      nMaterials=scene.nMaterials,nGroups=scene.nGroups,k=scene.k,d=scene.d,
      mu=scene.mu,eps=scene.eps,v_eps=scene.v_eps,collides=scene.collides);
  equation
    for i in 1:nBodies loop
      connect(frames[i],wrench[i].frame_b);
      contacts.frames[i].position=frames[i].r_0;
      contacts.frames[i].rotation=transpose(frames[i].R.T);
      contacts.frames[i].velocity=transpose(frames[i].R.T)*frames[i].v;
      contacts.frames[i].spin=transpose(frames[i].R.T)*frames[i].R.w;
      force[i,:]=contacts.frames[i].wrench[1:3];
      torque[i,:]=contacts.frames[i].wrench[4:6];
      wrench[i].force=force[i,:];
      wrench[i].torque=torque[i,:];
    end for;
    annotation(Documentation(info="<html><p>Use one assembly with an <code>inner MultiBodyLie.Collision.Scene</code> in the model containing the bodies. Connect each <code>frames[i]</code> to the frame that owns the corresponding body or articulated link. Each row of the shape table names its owner and its local placement. Shapes sharing a frame never collide. Use <code>bodyPairs</code> to exclude adjacent links and <code>scene.collides</code> to exclude group combinations.</p><p>Sphere bounds prune finite pairs. A plane projection prunes distant plane contacts. The scan uses fixed tables and is quadratic in the number of moving shapes. It evaluates the current pose and does not provide collision detection between integration steps. The existing primitive queries determine the supported pairs. An enabled unsupported pair is an error.</p></html>"));
  end WorldContacts;
end Collision;
