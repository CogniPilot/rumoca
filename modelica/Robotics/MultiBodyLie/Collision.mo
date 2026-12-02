within Robotics.MultiBodyLie;
package Collision "Collision shapes, the scene tables and contact points between shapes"
  extends .Robotics.Collision;
  import Geometry = .Robotics.Collision;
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
  // Robotics.MultiBodyLie.Contact.groundWrench written for an arbitrary unit normal. A contact point keeps its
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

  model Scene "The static shapes of the world, the materials and the groups that may collide"
    parameter Integer nStatic(min = 0) = 1 "Number of static shapes";
    parameter Integer nMaterials(min = 1) = 1 "Number of materials";
    parameter Integer nGroups(min = 1) = 1 "Number of collision groups";
    parameter ShapeKind staticKind[nStatic] = fill(ShapeKind.Plane, nStatic)
      "Kind of each static shape; the default scene is the ground plane z = 0 with normal +z";
    parameter Real staticR[nStatic, 3](each unit = "m") = zeros(nStatic, 3) "Origin of each static shape, world frame";
    parameter Real staticT[nStatic, 3, 3] = {identity(3) for i in 1:nStatic}
      "Rotation from the world frame to each static shape's frame";
    parameter Real staticSize[nStatic, 3](each unit = "m") = zeros(nStatic, 3)
      "Dimensions of each static shape; their meaning is given by the kind";
    parameter Integer staticMaterial[nStatic](each min = 1) = ones(nStatic) "Material row of each static shape";
    parameter Integer staticGroup[nStatic](each min = 1) = ones(nStatic) "Collision group of each static shape";
    parameter Real k[nMaterials](each unit = "N/m") = fill(1e5, nMaterials) "Contact stiffness of each material";
    parameter Real d[nMaterials](each unit = "s/m") = fill(0.5, nMaterials) "Hunt-Crossley damping of each material";
    parameter Real mu[nMaterials] = fill(0.8, nMaterials) "Friction coefficient of each material";
    parameter Real eps[nMaterials](each unit = "m") = fill(1e-4, nMaterials) "Penetration smoothing of each material";
    parameter Real v_eps[nMaterials](each unit = "m/s") = fill(0.01, nMaterials)
      "Friction regularization speed of each material";
    parameter Boolean collides[nGroups, nGroups] = fill(true, nGroups, nGroups)
      "collides[i, j] = true when a shape of group i may touch a shape of group j; must be symmetric";
  initial equation
    for i in 1:nStatic loop
      assert(staticMaterial[i] <= nMaterials, "A static shape names a material row the scene does not have");
      assert(staticGroup[i] <= nGroups, "A static shape names a collision group the scene does not have");
    end for;
    for i in 1:nGroups loop
      for j in 1:nGroups loop
        assert(collides[i, j] == collides[j, i], "The collides matrix of a scene must be symmetric");
      end for;
    end for;
  end Scene;


  model BodyShapes "Collision shapes of one rigid body against the static shapes of the scene: one force and torque at frame_a"
    parameter Integer n(min = 0) "Number of shapes";
    parameter ShapeKind kind[n] = fill(ShapeKind.Sphere, n) "Kind of each shape";
    parameter Real r[n, 3](each unit = "m") = zeros(n, 3) "Origin of each shape, resolved in frame_a";
    parameter Real T[n, 3, 3] = {identity(3) for i in 1:n} "Rotation from frame_a to each shape's frame";
    parameter Real size[n, 3](each unit = "m") = zeros(n, 3) "Dimensions of each shape; their meaning is given by the kind";
    parameter Integer material[n](each min = 1) = ones(n) "Material row of each shape in the scene's table";
    parameter Integer group[n](each min = 1) = ones(n) "Collision group of each shape";
    input Real v0[3](each unit = "m/s") "Velocity of the frame_a origin, world frame";
    outer Scene scene "The scene whose static shapes, materials and groups this body collides with";
    Interfaces.Frame_a frame_a;
    Forces.WorldForceAndTorque wrench(resolveInFrame = Types.ResolveInFrameB.world, animation = false);
    Real f[3](each unit = "N") "Total contact force, world frame";
    Real tau[3](each unit = "N.m") "Total contact torque about the frame_a origin, world frame";
  initial equation
    for i in 1:n loop
      assert(material[i] <= scene.nMaterials, "A body shape names a material row the scene does not have");
      assert(group[i] <= scene.nGroups, "A body shape names a collision group the scene does not have");
    end for;
  equation
    connect(frame_a, wrench.frame_b);
    (f, tau) = sceneWrench(frame_a.r_0, frame_a.R.T, frame_a.R.w, v0, kind, r, T, size, material, group,
      scene.staticKind, scene.staticR, scene.staticT, scene.staticMaterial, scene.staticGroup,
      scene.k, scene.d, scene.mu, scene.eps, scene.v_eps, scene.collides);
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
    parameter Integer nBodies(min=1)=1;
    parameter Integer nShapes(min=0)=0;
    parameter ShapeKind kind[nShapes]=fill(ShapeKind.Sphere,nShapes);
    parameter Integer owner[nShapes](each min=1,each max=nBodies)=fill(1,nShapes) "Body frame index for each shape";
    parameter Real r[nShapes,3](each unit="m")=zeros(nShapes,3) "Shape origins in their owner's frame";
    parameter Real T[nShapes,3,3]={identity(3) for i in 1:nShapes} "Rotation from owner frame to shape frame";
    parameter Real size[nShapes,3](each unit="m",each min=0)=zeros(nShapes,3);
    parameter Integer material[nShapes](each min=1)=ones(nShapes);
    parameter Integer group[nShapes](each min=1)=ones(nShapes);
    parameter Boolean bodyPairs[nBodies,nBodies]=fill(true,nBodies,nBodies) "Symmetric body-pair mask; a diagonal is ignored";
    outer Scene scene "Static shapes, material parameters and group mask shared by the world";
    Interfaces.Frame_a frames[nBodies];
    output Real force[nBodies,3](each unit="N");
    output Real torque[nBodies,3](each unit="N.m");
    output Real evaluatedPairs;
  protected
    Forces.WorldForceAndTorque wrench[nBodies](each resolveInFrame=Types.ResolveInFrameB.world,each animation=false);
    Real origin[nBodies,3],worldToBody[nBodies,9],velocity[nBodies,3],angularVelocity[nBodies,3];
  initial equation
    for i in 1:nBodies loop
      for j in 1:nBodies loop
        assert(bodyPairs[i,j]==bodyPairs[j,i],"WorldContacts.bodyPairs must be symmetric");
      end for;
    end for;
    for i in 1:nShapes loop
      assert(owner[i]>=1 and owner[i]<=nBodies,"WorldContacts shape has an invalid owner index");
      assert(kind[i]<>ShapeKind.Plane,"WorldContacts planes must be static scene shapes");
      assert(material[i]>=1 and material[i]<=scene.nMaterials,"WorldContacts shape has an invalid material row");
      assert(group[i]>=1 and group[i]<=scene.nGroups,"WorldContacts shape has an invalid group row");
    end for;
  equation
    for i in 1:nBodies loop
      connect(frames[i],wrench[i].frame_b);
      origin[i,:]=frames[i].r_0;
      worldToBody[i,:]=cat(1,frames[i].R.T[1,:],frames[i].R.T[2,:],frames[i].R.T[3,:]);
      velocity[i,:]=transpose(frames[i].R.T)*frames[i].v;
      angularVelocity[i,:]=transpose(frames[i].R.T)*frames[i].R.w;
      wrench[i].force=force[i,:];
      wrench[i].torque=torque[i,:];
    end for;
    (force,torque,evaluatedPairs)=worldWrenches(origin,worldToBody,velocity,angularVelocity,kind,owner,r,T,size,material,group,
      scene.staticKind,scene.staticR,scene.staticT,scene.staticSize,scene.staticMaterial,scene.staticGroup,
      scene.k,scene.d,scene.mu,scene.eps,scene.v_eps,scene.collides,bodyPairs);
    annotation(Documentation(info="<html><p>Use one assembly with an <code>inner Robotics.MultiBodyLie.Collision.Scene</code> in the model containing the bodies. Connect each <code>frames[i]</code> to the frame that owns the corresponding body or articulated link. Each row of the shape table names its owner and its local placement. Shapes sharing a frame never collide. Use <code>bodyPairs</code> to exclude adjacent links and <code>scene.collides</code> to exclude group combinations.</p><p>Sphere bounds prune finite pairs. A plane projection prunes distant plane contacts. The scan uses fixed tables and is quadratic in the number of moving shapes. It evaluates the current pose and does not provide collision detection between integration steps. The existing primitive queries determine the supported pairs. An enabled unsupported pair is an error.</p></html>"));
  end WorldContacts;
end Collision;
