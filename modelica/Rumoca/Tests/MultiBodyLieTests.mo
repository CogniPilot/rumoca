within Rumoca.Tests;
package MultiBodyLieTests "Gravity field, orientation residue, tree dynamics and ground contact of MultiBodyLie"
  model ShapeAppearance "Instances on one body can have independent visible and thermal appearance"
    inner MultiBodyLie.World world;
    MultiBodyLie.Geometry.VisualShapes shared(n=2,uri={"a","b"},bodyTemperature=285+time);
    MultiBodyLie.Geometry.VisualShapes distinct(n=2,uri={"c","d"},color={{30,40,50},{30,40,50}},
      temperature={290,300+time});
    MultiBodyLie.Geometry.VisualShapes empty(uri=fill("",0));
  equation
    connect(world.frame_b,shared.frame_a);
    connect(world.frame_b,distinct.frame_a);
    connect(world.frame_b,empty.frame_a);
    assert(abs(shared.temperature[1]-285-time)<1e-8 and
      abs(shared.temperature[2]-shared.temperature[1])<1e-8,"Body temperature inheritance");
    assert(distinct.color[1,2]==40 and abs(distinct.temperature[2]-distinct.temperature[1]-10-time)<1e-8,
      "Per-instance color and temperature");
  end ShapeAppearance;

  model FreeFall "A free body's centre of mass accelerates with the world's gravity field there"
    parameter MultiBodyLie.Types.GravityTypes gravityType=MultiBodyLie.Types.GravityTypes.UniformGravity
      annotation(Evaluate=true);
    parameter Real n[3]={0,-1,0};
    parameter Real mu(unit = "m3/s2")=3.986004418e14;
    parameter Real r_start[3](each unit = "m")=zeros(3);
    parameter Real r_CM[3](each unit = "m")={0.1,-0.05,0.02};
    inner MultiBodyLie.World world(gravityType=gravityType,n=n,mu=mu,enableAnimation=false);
    MultiBodyLie.Parts.Body body(m=2,r_CM=r_CM,I_11=0.04,I_22=0.05,I_33=0.06,I_21=0.002,
      r_0(start=r_start,each fixed=true),v_0(start={0.1,0.2,-0.3},each fixed=true),
      angles_fixed=true,w_0_fixed=true,w_0_start={0.3,-0.2,0.1});
    Real centre[3](each unit="m")=body.r_0+transpose(body.frame_a.R.T)*r_CM "Centre of mass, world";
    Real expected[3](each unit="m/s2") "Field at the centre of mass, world";
    Real centreAcceleration[3](each unit="m/s2") "Acceleration of the centre of mass, world";
  equation
    expected=if gravityType==MultiBodyLie.Types.GravityTypes.UniformGravity then world.g*n/sqrt(n*n)
      elseif gravityType==MultiBodyLie.Types.GravityTypes.PointGravity then -mu/(centre*centre)*centre/sqrt(centre*centre)
      else zeros(3);
    centreAcceleration=body.a_0+transpose(body.frame_a.R.T)*(cross(body.frame_a.a[1:3],r_CM)
      +cross(body.w_a,cross(body.w_a,r_CM)));
    for i in 1:3 loop
      assert(abs(body.g_0[i]-expected[i])<1e-9*max(1,abs(expected[i])),"Body gravity differs from the world field");
      assert(abs(centreAcceleration[i]-expected[i])<1e-6*max(1,abs(expected[i])),"Centre of mass does not fall with the field");
    end for;
  end FreeFall;

  model HalfTurnResidue "The orientation residue is the relative rotation vector, nonzero for a half turn"
    parameter Real halfTurn[3,3]=diagonal({-1,-1,1}) "Half turn about z";
    parameter Real small[3](each unit = "rad")={0.01,-0.02,0.015};
    Real halfTurnResidue[3](each unit = "rad")=MultiBodyLie.Frames.orientationResidue(halfTurn,identity(3));
    Real smallResidue[3](each unit = "rad")=MultiBodyLie.Frames.orientationResidue(
      transpose(LieGroups.SO3.Dcm.exp_map(small)),identity(3));
  equation
    assert(abs(sqrt(halfTurnResidue*halfTurnResidue)-Modelica.Constants.pi)<1e-9,
      "A half turn must leave a residue of length pi");
    for i in 1:3 loop
      // T maps world to frame, so the frame's rotation by small leaves the residue -small.
      assert(abs(smallResidue[i]+small[i])<1e-12,"Residue must be the relative rotation vector");
    end for;
  end HalfTurnResidue;

  model CenteredBody "A moving mass at the origin gives the same acceleration as a one-body tree"
    import Body = Rumoca.MultiBodyLie.ArticulatedBody;
    constant Real tensor[3,3]=[1.17,.03,-.21;.03,1.58,.11;-.21,.11,1.23];
    parameter Real factor[2,6]=Body.centralInertia(tensor);
    Real mass=2.1-.3*time;
    Real speed[6]={-.7,time,.19,.4,-.5,sin(time)};
    Real effort[6]={.23,-.3,.45,-.6,.5,.8};
    Real gravity[3]={-.3,.1,-9.79};
    Real direct[6]=Body.centeredAcceleration(speed,mass,factor,gravity,effort);
    Real tree[6]=Body.acceleration({0},zeros(0,3),zeros(0,3,3),zeros(0,3),zeros(0),
      speed,{Rumoca.MultiBodyLie.Math.spatialInertia(mass,zeros(3),tensor)},zeros(0),gravity,effort);
  equation
    assert(max(abs(direct-tree))<1e-12,"The centered solve must retain the fully coupled inertia tensor");
  end CenteredBody;

  model FloatingTree "Math.floatingTreeDynamics agrees with the articulated-body components"
    parameter Real g(unit = "m/s2")=9.80665;
    parameter Real n[3]={0.2,-1,0.3};
    Tests.RevoluteArmatureTests.Chain chain(folded=true,world(g=g,n=n));
    Real massMatrix[8,8];
    Real bias[8];
    Real acceleration[8] "Root body {dw; dv}, then joint accelerations";
    Real rootAcceleration[3](each unit="m/s2") "World acceleration of the root origin from the tree solve";
  equation
    (massMatrix,bias,acceleration)=MultiBodyLie.Math.floatingTreeDynamics(
      {0,1,2},
      {zeros(3),chain.link.r},
      {identity(3),identity(3)},
      {chain.first.n,chain.second.n},
      {chain.first.phi,chain.second.phi},
      cat(1,chain.base.w_a,chain.base.frame_a.v,{chain.first.w,chain.second.w}),
      {MultiBodyLie.Math.spatialInertia(chain.base.m,chain.base.r_CM,
         {{chain.base.I_11,chain.base.I_21,chain.base.I_31},{chain.base.I_21,chain.base.I_22,chain.base.I_32},{chain.base.I_31,chain.base.I_32,chain.base.I_33}}),
       MultiBodyLie.Math.spatialInertia(chain.link.m,chain.link.r_CM,
         {{chain.link.I_11,chain.link.I_21,chain.link.I_31},{chain.link.I_21,chain.link.I_22,chain.link.I_32},{chain.link.I_31,chain.link.I_32,chain.link.I_33}}),
       MultiBodyLie.Math.spatialInertia(chain.tip.m,chain.tip.r_CM,
         {{chain.tip.I_11,chain.tip.I_21,chain.tip.I_31},{chain.tip.I_21,chain.tip.I_22,chain.tip.I_32},{chain.tip.I_31,chain.tip.I_32,chain.tip.I_33}})},
      {chain.first.armature,chain.second.armature},
      chain.base.frame_a.R.T*(g*n/sqrt(n*n)),
      cat(1,zeros(6),{chain.drive1.command,chain.drive2.command}));
    rootAcceleration=transpose(chain.base.frame_a.R.T)*(acceleration[4:6]+cross(chain.base.w_a,chain.base.frame_a.v));
    assert(abs(acceleration[7]-chain.first.a)<1e-8,"First joint acceleration differs from the component pass");
    assert(abs(acceleration[8]-chain.second.a)<1e-8,"Second joint acceleration differs from the component pass");
    for i in 1:3 loop
      assert(abs(acceleration[i]-chain.base.frame_a.a[i])<1e-8,"Root angular acceleration differs from the component pass");
      assert(abs(rootAcceleration[i]-chain.base.a_0[i])<1e-8,"Root linear acceleration differs from the component pass");
    end for;
  end FloatingTree;

  model ArticulatedSlider "An actuated slider and body load accelerate a free base together"
    import Body = Rumoca.MultiBodyLie.ArticulatedBody;
    import Spatial = Rumoca.MultiBodyLie.Math;
    constant Real inertia[2,6,6] = {
      Spatial.spatialInertia(2,zeros(3),identity(3)),
      Spatial.spatialInertia(1,zeros(3),identity(3))};
    Real acceleration[7];
  equation
    acceleration = Body.acceleration({0,1},zeros(1,3),{identity(3)},{{2,0,0}},
      {time},zeros(7),inertia,{0.5},zeros(3),{0,0,0,0,0,0,2},
      prismatic={true},bodyWrench={{0,0,0,0,0,0},{0,0,0,1,0,0}});
    assert(max(abs(acceleration-{0,0,0,-3/7,0,0,16/7})) < 1e-12,
      "The slider and the body load must conserve the floating system's momentum");
  end ArticulatedSlider;

  model TranslationInvariance "A distant world origin preserves relative mechanics and ground depth"
    import Spatial = Rumoca.MultiBodyLie.Math;
    import Dynamics = Rumoca.MultiBodyLie.CenterOfMassFrame;
    import Contact = Rumoca.MultiBodyLie.Contact;
    parameter Real elevation(unit="m")=1e16;
    constant Real speed[7]={0.2,0.3,0.4,0.5,0.1,0.2,0.3};
    constant Real inertia[2,6,6]={
      Spatial.spatialInertia(2,{0.25,0,0},identity(3)),
      Spatial.spatialInertia(3,{0.125,0.25,0},2*identity(3))};
    Real mass[7,7], shiftedMass[7,7], bias[7], shiftedBias[7];
    Real force[3], shiftedForce[3], torque[3], shiftedTorque[3];
  equation
    (mass,bias)=Dynamics.massAndBias({0,1},{{0,0,0},{4,0,0}},
      {identity(3),identity(3)},{{0,0,1}},inertia,{0.1},speed,{0,0,-9.81});
    (shiftedMass,shiftedBias)=Dynamics.massAndBias({0,1},
      {{elevation,elevation,elevation},{elevation+4,elevation,elevation}},
      {identity(3),identity(3)},{{0,0,1}},inertia,{0.1},speed,{0,0,-9.81});
    (force,torque)=Contact.groundWrench(zeros(3),identity(3),zeros(3),zeros(3),
      {{0,0,0.099}},{0.1},1e5,0.5,0.8,1e-4,0.01,0);
    (shiftedForce,shiftedTorque)=Contact.groundWrench({0,0,elevation},
      identity(3),zeros(3),zeros(3),{{0,0,0.099}},{0.1},1e5,0.5,0.8,1e-4,0.01,elevation);
    assert(max(abs(shiftedMass-mass))<1e-12 and max(abs(shiftedBias-bias))<1e-12,
      "Inertia and bias must be invariant under a common translation");
    assert(max(abs(shiftedForce-force))<1e-12 and max(abs(shiftedTorque-torque))<1e-12,
      "Translating the body and ground together must preserve contact");
  end TranslationInvariance;

  model PackedBodyInertia "Packed projection agrees with dense inertia on a moving branched tree"
    import Dynamics = Rumoca.MultiBodyLie.CenterOfMassFrame;
    import Spatial = Rumoca.MultiBodyLie.Math;
    import Tree = Rumoca.LinearAlgebra.Sparse.TreeLDL;
    constant Integer parent[4] = {0,1,2,1};
    constant Integer coordinateParent[9] = Tree.expandRoot(parent,6);
    constant Integer start[10] = Tree.rowStarts(coordinateParent);
    constant Integer entries = start[10]-1;
    constant Integer row[entries] = Tree.rowIndices(start,entries);
    constant Integer column[entries] = Tree.columnIndices(coordinateParent,entries,start);
    constant Real localAxis[3,3] = {{1,0,0},{0,1,0},{0,0,1}};
    constant Real inertia[4,6,6] = {Spatial.spatialInertia(i,{0.1*i,0.2,0.3},i*identity(3)) for i in 1:4};
    constant Real armature[3] = {0.2,0.4,0.5};
    constant Real speed[9] = {0.2,-0.3,0.4,0.5,-0.1,0.2,0.3,-0.4,0.5};
    constant Real gravity[3] = {0,0,-9.81};
    Real phase(start=0,fixed=true);
    Real angle[3], jointRotation[3,3,3];
    Real position[4,3], rotation[4,3,3], axis[3,3];
    Real dense[9,9], denseBias[9], packed[entries], packedBias[9];
  equation
    der(phase) = 1;
    angle = {phase,-phase,2*phase};
    jointRotation = {Spatial.axisRotation(localAxis[i,:],angle[i]) for i in 1:3};
    (position, rotation) = Spatial.revoluteTreePose(parent,localAxis,
      {identity(3),identity(3),identity(3)},localAxis,angle,
      {phase,2*phase,3*phase},Spatial.axisRotation({0,0,1},phase),jointRotation);
    axis = {rotation[i+1,:,:]*localAxis[i,:] for i in 1:3};
    (dense, denseBias) = Dynamics.massAndBias(parent,position,rotation,axis,inertia,armature,speed,gravity);
    (packed, packedBias) = Dynamics.packedMassAndBias(parent,position,rotation,axis,inertia,armature,speed,gravity,row,column);
    assert(max(abs(packed-Tree.packLower(dense,start,column))) < 1e-12,
      "Independent packed entries must agree with the dense projection");
    assert(max(abs(packedBias-denseBias)) < 1e-12, "Packed inertia must retain the dense bias");
  end PackedBodyInertia;

  model BranchKinematics "Branch ownership retains the parent-first pose of every body"
    import Branches = Rumoca.MultiBodyLie.KinematicBranches;
    import Spatial = Rumoca.MultiBodyLie.Math;
    import Quat = Rumoca.LieGroups.SO3.Quat;
    constant Integer parent[5] = {0,1,2,2,1};
    constant Integer depth[5] = Branches.depths(parent);
    constant Boolean leaf[5] = Branches.leaves(parent);
    constant Integer path[3,3] = Branches.paths(parent,depth,leaf,3,3);
    constant Integer owner[5] = Branches.owners(path,5);
    constant Real offset[4,3] = {{1,0,0},{0,2,0},{0,0,3},{1,-1,0}};
    constant Real axis[4,3] = {{0,0,1},{0,1,0},{1,0,0},{0,0,1}};
    parameter Real mount[4,3,3] = {Spatial.axisRotation(axis[i,:],0.2*i) for i in 1:4}
      annotation(Evaluate=false);
    Real phase(start=0, fixed=true);
    Real angle[4] = {phase, -2*phase, 0.5*phase, 3*phase};
    Real rootPosition[3] = {phase,1+phase,2*phase};
    Real rootRotation[3,3] = Spatial.axisRotation({1,0,0},phase);
    Real jointRotation[4,3,3] = {Spatial.axisRotation(axis[i,:],angle[i]) for i in 1:4};
    Real position[5,3], rotation[5,3,3], referencePosition[5,3], referenceRotation[5,3,3];
  equation
    der(phase) = 1;
    (position, rotation) = Branches.pose(path,depth,owner,offset,
      {Quat.product(Quat.from_DCM(mount[i,:,:]),Quat.exp_map(axis[i,:]*angle[i])) for i in 1:4},
      rootPosition,Quat.exp_map({phase,0,0}));
    (referencePosition, referenceRotation) = Spatial.revoluteTreePose(parent,offset,mount,
      axis,angle,rootPosition,rootRotation,jointRotation);
    assert(max(abs(position-referencePosition)) < 1e-12 and
      max(abs(rotation-referenceRotation)) < 1e-12,"Branches must publish the parent-first pose");
  end BranchKinematics;

  model SparseTreeInertia "A branching inertia factor can solve more than one generalized effort"
    import Inertia = Rumoca.LinearAlgebra.Sparse.TreeLDL;
    import Integrator = Rumoca.MultiBodyLie.Integration;
    constant Integer parent[5] = {0,1,2,1,4};
    constant Integer rowStart[6] = Inertia.rowStarts(parent);
    constant Integer columns[11] = Inertia.columnIndices(parent,11,rowStart);
    parameter Real mass[5,5] = [10,1,1,1,1; 1,6,1,0,0; 1,1,5,0,0; 1,0,0,6,1; 1,0,0,1,5];
    parameter Real rhs[5] = {1,2,3,4,5};
    Real errors[4];
  protected
    function check
      input Real mass[5,5];
      input Real rhs[5];
      input Integer rowStart[6];
      input Integer columns[11];
      output Real errors[4];
    protected
      Real packed[11];
      Real factor[11];
      Real inverseDiagonal[5];
      Real invalidFactor[11];
      Real invalidInverse[5];
      Boolean accepted;
      Boolean invalidAccepted;
      Real secondRhs[5];
      Real first[5];
      Real second[5];
      Real sparseStep[5];
      Real denseStep[5];
      Real fallbackStep[5];
    algorithm
      packed := Inertia.packLower(mass,rowStart,columns);
      (factor,inverseDiagonal,accepted) := Inertia.factor(packed,rowStart,columns);
      (invalidFactor,invalidInverse,invalidAccepted) := Inertia.factor(-packed,rowStart,columns);
      secondRhs := cat(1,{5},rhs[1:4]);
      first := Inertia.solveFactored(factor,rhs,inverseDiagonal,rowStart,columns);
      second := Inertia.solveFactored(factor,secondRhs,inverseDiagonal,rowStart,columns);
      sparseStep := Integrator.dampedTreeVelocity(mass,packed,rowStart,columns,zeros(5),rhs,ones(5),0.01);
      denseStep := Integrator.dampedVelocity(mass,zeros(5),rhs,ones(5),0.01);
      fallbackStep := Integrator.dampedTreeVelocity(mass,-packed,rowStart,columns,zeros(5),rhs,ones(5),0.01);
      errors := {if accepted and not invalidAccepted then 0 else 1,
        max(max(abs(mass*first-rhs)),max(abs(mass*second-secondRhs))),
        max(abs(sparseStep-denseStep)),max(abs(fallbackStep-denseStep))};
    end check;
  equation
    errors = check(mass,rhs,rowStart,columns);
    assert(errors[1] < 0.5, "Sparse inertia must reject nonpositive pivots");
    assert(errors[2] < 1e-12, "A branched sparse factor must solve both efforts");
    assert(errors[3] < 1e-12 and errors[4] < 1e-14,
      "Tree damping must solve the same implicit equation and fall back on a rejected pivot");
  end SparseTreeInertia;

  model PhysicalInertia "Principal moment validation and invariance of kinetic energy"
    import Spatial = Rumoca.MultiBodyLie.Math;
    parameter Real q[4] = {cos(0.3),0,0,sin(0.3)};
    parameter Real principal[3] = {2,3,4};
    parameter Real center[3] = {0.1,-0.2,0.3};
    parameter Real angular[3] = {0.3,0.2,-0.1};
    Real v[6];
    Real localAngular[3];
    Real centerVelocity[3];
    Real energy;
  equation
    v = cat(1,angular,{time,0.4,0.5});
    localAngular = MultiBodyLie.Frames.axisRotationT(3,0.6)*angular;
    centerVelocity = v[4:6]+cross(angular,center);
    energy = v*(Spatial.principalSpatialInertia(5,center,q,principal)*v);
    assert(abs(energy-(localAngular*(principal .* localAngular)+5*(centerVelocity*centerVelocity))) < 1e-12,
      "Spatial inertia must reproduce twice the kinetic energy at the centre of mass");
    assert(Spatial.validPrincipalInertia(3,{2,1,1}) and Spatial.validPrincipalInertia(0,zeros(3)),
      "Planar mass and a fixed zero-mass attachment are valid");
    assert(not Spatial.validPrincipalInertia(-1,{1,1,1}) and
      not Spatial.validPrincipalInertia(1,{1,1,-1}) and
      not Spatial.validPrincipalInertia(1,{1,1,3}) and
      not Spatial.validPrincipalInertia(0,{1,1,1}),"Invalid mass properties must be rejected");
  end PhysicalInertia;

  model ScaledTreeInertia "A high-ratio branching tree and precision-selective pivot rejection"
    import Inertia = Rumoca.LinearAlgebra.Sparse.TreeLDL;
    constant Integer parent[12] = {0,1,2,3,4,5,6,3,8,9,10,11};
    constant Integer start[13] = Inertia.rowStarts(parent);
    constant Integer column[58] = Inertia.columnIndices(parent,58,start);
    constant Real scale[12] = {1e-20,1e8,1,1e-4,1e10,1e-3,1e-7,1e9,1e-14,3,1e12,1e-9};
    parameter Real mass[12,12] = {{if i == j then scale[i]^2 else
      if parent[i] == j or parent[j] == i then 0.2*scale[i]*scale[j] else 0
      for j in 1:12} for i in 1:12};
    Real error[2];
    Boolean accepted;
    Boolean accept32;
    Boolean accept64;
  protected
    Real lower[58];
    Real inverseDiagonal[12];
    Real equilibration[12];
    Real rhs[12];
    Real solution[12];
    Real second[12];
    function acceptNearDependent
      input Real epsilon;
      output Boolean accepted;
    protected
      Real lower[3];
      Real inverseDiagonal[2];
      Real scale[2];
    algorithm
      (lower,inverseDiagonal,scale,accepted) :=
        Rumoca.LinearAlgebra.Sparse.TreeLDL.factorScaled({1,1-1e-8,1},{1,2,4},{1,1,2},epsilon);
    end acceptNearDependent;
  equation
    (lower,inverseDiagonal,equilibration,accepted) = Inertia.factorScaled(
      Inertia.packLower(mass,start,column),start,column,2^(-23.0));
    rhs = scale .* {i+time for i in 1:12};
    solution = Inertia.solveScaled(lower,rhs,inverseDiagonal,equilibration,start,column);
    second = Inertia.solveScaled(lower,scale,inverseDiagonal,equilibration,start,column);
    error = {max(abs((mass*solution-rhs) ./ scale)),max(abs((mass*second-scale) ./ scale))};
    accept32 = acceptNearDependent(2^(-23.0));
    accept64 = acceptNearDependent(2^(-52.0));
    assert(accepted and max(error) < 1e-10,"The same factor must solve both scaled efforts");
    assert(not accept32 and accept64,"The near-dependent pivot must be rejected at the binary32 threshold");
  end ScaledTreeInertia;

  model ArticulatedSpherical "A single spherical joint with coupled inertia and reflected armature"
    import Body = Rumoca.MultiBodyLie.ArticulatedBody;
    import Spatial = Rumoca.MultiBodyLie.Math;
    constant Real inertia[2,6,6] = {
      Spatial.spatialInertia(2,{0.3,0.2,0.1},diagonal({1.0,1.5,2.0})),
      Spatial.spatialInertia(1,{0.1,-0.2,0.2},[2,0.3,0.2; 0.3,2.5,0.6; 0.2,0.6,3])};
    constant Real armature[3,3] = [0.2,0.05,0; 0.05,0.3,-0.04; 0,-0.04,0.4];
    constant Real S[6,3] = cat(1,identity(3),zeros(3,3));
    constant Real offset[3] = {0.1,0.3,-0.5};
    constant Real bodyWrench[2,6] = {{0,0.1,0,0,1,0},{0.2,0,0,0,0,1}};
    Real rotation[3,3];
    Real X[6,6];
    Real B[6,9];
    Real mass[9,9];
    Real effort[9];
    Real acceleration[9];
  equation
    rotation = MultiBodyLie.Frames.axisRotationT(2,0.4+time);
    X = Spatial.motionTransform(rotation,offset);
    B = cat(2,X,S);
    mass = cat(1,cat(2,inertia[1,:,:],zeros(6,3)),cat(2,zeros(3,6),armature))
      +transpose(B)*inertia[2,:,:]*B;
    effort = {0.3,-0.7,0.3,-0.2,0.4,0.9,1,2,-0.5};
    acceleration = Body.blockAcceleration({0,1},{3},{rotation},{offset},{S},zeros(1,6),
      zeros(9),inertia,{armature},zeros(3),effort,bodyWrench);
    assert(max(abs(mass*acceleration-effort-cat(1,bodyWrench[1,:],zeros(3))
      -transpose(B)*bodyWrench[2,:])) < 1e-11,"Block elimination must match dense generalized force balance");
  end ArticulatedSpherical;

  model ArticulatedMixedMotion "Block recursion reduces to mixed scalar joints under motion and load"
    import Body = Rumoca.MultiBodyLie.ArticulatedBody;
    import Spatial = Rumoca.MultiBodyLie.Math;
    constant Real inertia[3,6,6] = {
      Spatial.spatialInertia(3,{0.2,0.1,-0.2},identity(3)),
      Spatial.spatialInertia(2,{0.2,-0.3,0.1},identity(3)),
      Spatial.spatialInertia(1,{0.3,0.1,0.2},identity(3))};
    constant Real speed[8] = {0.3,-0.4,0.2,1,0.2,-0.1,0.3,-0.2};
    constant Real effort[8] = {1,2,3,-1,0,1,3,2};
    constant Real load[3,6] = {{0,0,0,0,0,0},{1,0,0,0,0.2,0},{0,0,0,-1,0,0}};
    constant Real gravity[3] = {0,0,-9.81};
    Real scalar[8];
    Real blocked[8];
    Real S[2,6,2];
    Real reflected[2,2,2];
  equation
    S = {cat(2,[0;0;1;0;0;0],ones(6,1)),cat(2,[0;0;0;0;1;0],ones(6,1))};
    reflected = {[0.3,2;2,4],[0.1,3;3,4]};
    scalar = Body.acceleration({0,1,2},{{0.2,0,0},{0,0,0.3}},{identity(3),identity(3)},
      {{0,0,1},{0,1,0}},{0.4+time,0.2},speed,inertia,{0.3,0.1},gravity,effort,
      {false,true},load);
    blocked = Body.blockAcceleration({0,1,2},{1,1},
      {MultiBodyLie.Frames.axisRotationT(3,0.4+time),identity(3)},{{0.2,0,0},{0,0.2,0.3}},
      S,zeros(2,6),speed,inertia,reflected,gravity,effort,load);
    assert(max(abs(blocked-scalar)) < 1e-11,"Mixed blocks must preserve the moving-frame terms and loads");
  end ArticulatedMixedMotion;

  model TreeConstraintResponse "Reuse the same inertial factor for a near-toggle four-bar and contact"
    import Inertia = Rumoca.LinearAlgebra.Sparse.TreeLDL;
    import Constraints = Rumoca.MultiBodyLie.TreeConstraints;
    constant Real mass[3,3] = diagonal({2.0,3.0,4.0});
    constant Integer start[4] = {1,2,3,4};
    constant Integer column[3] = {1,2,3};
    parameter Real epsilon = 2^(-52.0);
    Real lower[3];
    Real inverseDiagonal[3];
    Real scale[3];
    Boolean factored;
    Real jacobian[2,3];
    Real motion[3,2];
    Real delassus[2,2];
    Real correction[3];
    Real force[2];
    Boolean closed;
    Real rejected[3];
    Real rejectedForce[2];
    Boolean redundantAccepted;
    Real impactMotion[3,3];
    Real impactDelassus[3,3];
    Real velocity[3];
    Real impulse[3];
    Boolean contact;
    constant Real free[3] = {-1,0.1,-0.1};
    constant Real freeSlide[3] = {-1,1,-1};
    Real slideVelocity[3];
    Real slideImpulse[3];
    Boolean slide;
  algorithm
    when initial() then
      (lower,inverseDiagonal,scale,factored) := Inertia.factorScaled({2,3,4},start,column,epsilon);
      // Three unit links with absolute angles {delta,0,-delta} close on a horizontal ground link.
      jacobian := {{-sin(1e-6),0,sin(1e-6)},{cos(1e-6),1,cos(1e-6)}};
      (motion,delassus) := Constraints.response(lower,inverseDiagonal,start,column,jacobian,scale);
      (correction,force,closed) := Constraints.projectBilateral(
        motion,delassus,free,-jacobian*free,epsilon);
      (rejected,rejectedForce,redundantAccepted) := Constraints.projectBilateral(
        motion,[1,1;1,1],free,{1,1},epsilon);
      (impactMotion,impactDelassus) := Constraints.response(
        lower,inverseDiagonal,start,column,identity(3),scale);
      (velocity,impulse,contact) := Constraints.frictionalImpact(
        impactMotion,impactDelassus,free,free,{0.5});
      (slideVelocity,slideImpulse,slide) := Constraints.frictionalImpact(
        impactMotion,impactDelassus,freeSlide,freeSlide,{0.5});
    end when;
  equation
    assert(factored and closed and max(abs(jacobian*correction)) < 1e-12 and
      max(abs(mass*(correction-free)-transpose(jacobian)*force)) < 1e-10,
      "Near-toggle closure must satisfy the constraints and generalized force balance");
    assert(not redundantAccepted and max(abs(rejected-free)) < 1e-15 and max(abs(rejectedForce)) < 1e-15,
      "A dependent closure must leave the free result intact");
    assert(contact and max(abs(velocity)) < 1e-10 and max(abs(mass*(velocity-free)-impulse)) < 1e-12,
      "A sticking touchdown must resolve closing velocity and conserve generalized impulse");
    assert(slide and slideVelocity[1] >= -1e-12 and
      abs(sqrt(slideImpulse[2]^2+slideImpulse[3]^2)-0.5*slideImpulse[1]) < 1e-10 and
      slideVelocity*(mass*slideVelocity) < freeSlide*(mass*freeSlide),
      "A sliding touchdown must have a feasible impulse and dissipate kinetic energy");
  end TreeConstraintResponse;

  model DampedFloatingStep "Implicit damping and body-frame rotation before advancing coordinates"
    import Integrator = Rumoca.MultiBodyLie.Integration;
    parameter Real diagonalMass[7] = {3,3,3,2,2,2,1};
    parameter Real mass[7,7] = diagonal(diagonalMass);
    parameter Real position[8] = {1,2,3,sqrt(0.5),sqrt(0.5),0,0,0.1};
    parameter Real velocity[7] = {1,2,3,0,0,2,-1};
    parameter Real force[7] = {5,-4,3,0,0,4,3};
    parameter Real damping[7] = {0,0,0,0,0,5,2};
    parameter Real step(unit = "s") = 0.05;
    parameter Integer rowStart[8] = 1:8;
    parameter Integer columns[7] = 1:7;
    Real nextPosition[8];
    Real nextVelocity[7];
    Real sparsePosition[8];
    Real sparseVelocity[7];
    Real expectedVelocity[7];
    Real halfAngle;
  equation
    (nextPosition,nextVelocity) = Integrator.dampedFloatingEuler(
      mass,position,velocity,force,damping,step,false,diagonalMass,rowStart,columns);
    (sparsePosition,sparseVelocity) = Integrator.dampedFloatingEuler(
      mass,position,velocity,force,damping,step,true,diagonalMass,rowStart,columns);
    expectedVelocity = velocity + {step*force[i]/(diagonalMass[i]+step*damping[i]) for i in 1:7};
    halfAngle = step*expectedVelocity[6]/2;
    assert(max(abs(nextVelocity-expectedVelocity)) < 1e-14,
      "Implicit damping must be applied before position advancement");
    assert(max(abs(nextPosition[4:7] - sqrt(0.5)*{cos(halfAngle),cos(halfAngle),-sin(halfAngle),sin(halfAngle)})) < 1e-14,
      "The quaternion increment must act in the body frame");
    assert(max(abs(nextPosition[1:3]-position[1:3]-step*expectedVelocity[1:3])) < 1e-14
      and abs(nextPosition[8]-position[8]-step*expectedVelocity[7]) < 1e-14,
      "Translation and joint angles must advance with the accepted velocity");
    assert(max(abs(nextVelocity-sparseVelocity)) < 1e-14 and max(abs(nextPosition-sparsePosition)) < 1e-14,
      "Dense and sparse inertia must produce the same floating-body step");
  end DampedFloatingStep;

  model GroundSphere "Hunt-Crossley normal force, regularized friction and torque of one sphere"
    parameter Real k(unit = "N/m")=1e4;
    parameter Real d(unit = "s/m")=0.5;
    parameter Real mu=0.8;
    parameter Real eps(unit = "m")=1e-4;
    parameter Real v_eps(unit = "m/s")=0.01;
    parameter Real radius(unit = "m")=0.01;
    parameter Real depth(unit = "m")=0.002 "Penetration of the sphere's lowest point";
    parameter Real slip[2](each unit = "m/s")={0.03,-0.04} "Sliding velocity of the frame origin, world";
    parameter Real sink(unit = "m/s")=-0.05 "Vertical velocity, world (negative = moving into the ground)";
    parameter Real centre[1,3](each unit = "m")={{0.02,0,0}} "Sphere centre in frame_a";
    Real f[3](each unit = "N");
    Real tau[3](each unit = "N.m");
    Real fClear[3](each unit = "N");
    Real tauClear[3](each unit = "N.m");
    Real fn(unit = "N") "Expected normal force";
    Real expectedTorque[3](each unit = "N.m") "Expected force at the lowest point, moment about the origin";
    Real vt(unit = "m/s") "Expected regularized slip speed";
  equation
    // frame_a level with the world, origin chosen so the sphere bottom is depth below z = 0.
    (f,tau)=MultiBodyLie.Contact.groundWrench({0,0,radius-depth},identity(3),zeros(3),
      {slip[1],slip[2],sink},centre,{radius},k,d,mu,eps,v_eps);
    (fClear,tauClear)=MultiBodyLie.Contact.groundWrench({0,0,1},identity(3),zeros(3),
      {slip[1],slip[2],sink},centre,{radius},k,d,mu,eps,v_eps);
    fn=k*MultiBodyLie.Contact.contactSoftplus(depth,eps)*MultiBodyLie.Contact.contactSoftplus(1-d*sink,0.05);
    vt=sqrt(slip*slip+v_eps^2);
    expectedTorque=cross({centre[1,1],centre[1,2],centre[1,3]-radius},f);
    assert(abs(f[3]-fn)<1e-9*fn,"Normal force must follow the smooth Hunt-Crossley law");
    assert(abs(f[1]+mu*fn*slip[1]/vt)<1e-9*fn and abs(f[2]+mu*fn*slip[2]/vt)<1e-9*fn,
      "Friction must oppose the slip with regularized Coulomb magnitude");
    for i in 1:3 loop
      assert(abs(tau[i]-expectedTorque[i])<1e-12,"Torque must be the contact force at the sphere's lowest point");
      assert(abs(fClear[i])+abs(tauClear[i])<1e-300,"A sphere clear of the ground carries no force");
    end for;
  end GroundSphere;

  model FreeBodyBias "The bias derivative of a free body against its rigid-body closed form"
    import Free = Rumoca.MultiBodyLie.FreeBodyImplicit;
    parameter Real mass=2.5, step=0.01;
    parameter Real center[3]={0.02,-0.03,0.05};
    parameter Real inertia[3,3]=[0.4,0.01,0;0.01,0.5,0.02;0,0.02,0.6];
    parameter Real acceleration[3]={1,2,3}, linear[3]={-1,0.5,0.25}, angular[3]={2,-3,1};
    Real omega[3]={0.3+time,-0.7,1.1};
    Real columns[6,3]=Free.velocityColumns(identity(3),omega,mass,center,inertia);
    Real load[6]=Free.gyroLoad(omega,mass,center,inertia,step,cat(1,acceleration,linear,angular));
    Real withPrior[6]=Free.gyroLoad(omega,mass,center,inertia,step,
      cat(1,acceleration,linear,angular),linear,angular);
    Real centripetal[3]=cross(omega,cross(omega,center));
    // The bias is quadratic in omega, so its derivative times omega is twice the bias.
    Real linearError[3]=columns[1:3,:]*omega+2*centripetal;
    Real angularError[3]=columns[4:6,:]*omega
      -2*(cross(omega,inertia*omega)+mass*cross(center,centripetal));
    // The derivative is linear in omega, so its gradient times omega is its own value.
    Real gradientError=load[4:6]*omega-step*(mass*linear*(columns[1:3,:]*acceleration)
      -angular*(columns[4:6,:]*acceleration));
    Real rotationError[3]=load[1:3]-step*mass*cross(columns[1:3,:]*acceleration,linear);
  equation
    assert(max(abs(withPrior-load-cat(1,linear,angular)))<1e-12,
      "The gyroscopic adjoint must add to the rotation and rate covectors");
    assert(max(abs(linearError))<1e-12 and max(abs(angularError))<1e-12,
      "The velocity derivative must agree with the centripetal and gyroscopic bias");
    assert(abs(gradientError)<1e-12 and max(abs(rotationError))<1e-12,
      "The gyroscopic load must be the gradient of the bias derivative");
  end FreeBodyBias;

  model BoxScenePairOrder "Mixed contacts use the sphere first without moving the source row"
    import Box = Rumoca.MultiBodyLie.BoxManifold;
    final parameter Integer table[8,3] = Box.appendBody({1,2,3},[0,1;1,2;1,3;2,3],
      {0.075,0,0.04});
    final parameter Integer expected[8,3] = [0,1,1;0,4,0;2,1,2;1,3,3;1,4,0;2,3,4;2,4,0;3,4,0];
  equation
    assert(max(abs(table-expected)) == 0,"A mixed contact must preserve its ID, material and body order");
  end BoxScenePairOrder;

  model BoxPoseDirections "Rotating a box or a capsule turns its axes, and a corner force has its moment"
    import Box = Rumoca.MultiBodyLie.BoxManifold;
    parameter Real frame[15]={1,2,3,0.36,0.48,-0.8,-0.8,0.6,0,0.48,0.64,0.6,0.5,0.25,0.125};
    Real capsule[8]={0.1,0.2,0.3,0.6+time,0.8,0,0.4,0.1};
    Real capsuleTurn[23]=Box.poseDirection(capsule,frame,4);
    Real boxTurn[23]=Box.poseDirection(capsule,frame,10);
    Real force[3]={1+time,-2,3};
    Real load[6]=Box.cornerLoad({0.1,0.2,0.3,1,0,0,0,0.5,0.25,0.125},1,cat(1,force,zeros(10)));
    Real arm[3]=Box.cornerSigns(1).*{0.5,0.25,0.125};
  equation
    assert(max(abs(capsuleTurn[4:6]-{capsule[6],0,-capsule[4]}))<1e-14,"The capsule's shaft turns about y");
    assert(max(abs(boxTurn[12:20]-{frame[6],0,-frame[4],frame[9],0,-frame[7],frame[12],0,-frame[10]}))<1e-14,
      "Each box axis turns about y");
    assert(max(abs(load[4:6]-cross(arm,load[1:3])))<1e-14,"The corner force must carry its moment");
  end BoxPoseDirections;

  model Suite "Uniform, point and absent gravity; residue; tree dynamics; contact"
    FreeFall uniform;
    FreeFall uniformDown(n={0,0,-1});
    FreeFall point(gravityType=MultiBodyLie.Types.GravityTypes.PointGravity,r_start={7.0e6,1.0e5,-2.0e5});
    FreeFall none(gravityType=MultiBodyLie.Types.GravityTypes.NoGravity);
    HalfTurnResidue residue;
    FloatingTree tree;
    CenteredBody centered;
    SparseTreeInertia sparseInertia;
    DampedFloatingStep floatingStep;
    GroundSphere sphere;
    annotation(experiment(StartTime=0,StopTime=0.1,Interval=0.002,Tolerance=1e-8));
  end Suite;

  model NumericalSuite "Mass, block joint and constraint-space checks without an assembled DAE"
    PhysicalInertia physicalInertia;
    ScaledTreeInertia scaledInertia;
    ArticulatedSpherical spherical;
    ArticulatedMixedMotion mixedMotion;
    TreeConstraintResponse treeConstraints;
    FreeBodyBias freeBodyBias;
    BoxScenePairOrder boxScenePairOrder;
    BoxPoseDirections boxPoseDirections;
    annotation(experiment(StartTime=0,StopTime=0.01,Interval=0.01,Tolerance=1e-8));
  end NumericalSuite;
  annotation(Documentation(info="<html>
<p>Compare <a href=\"modelica://Rumoca.Tests.MultiBodyLieTests.FreeFall\">FreeFall</a> with
the imposed gravitational acceleration.
<a href=\"modelica://Rumoca.Tests.MultiBodyLieTests.ShapeAppearance\">ShapeAppearance</a>
isolates a different issue, whether shapes on one body retain distinct visual properties.</p>
</html>"));
end MultiBodyLieTests;
