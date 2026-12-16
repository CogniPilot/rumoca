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

  model SparseTreeInertia "A branching inertia factor can solve more than one generalized effort"
    import Inertia = Rumoca.MultiBodyLie.TreeInertia;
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

  model QuaternionTreePose "Revolute body frames preserve offset joint anchors"
    Real position[3, 3];
    Real orientation[3, 4];
    Real anchor[2, 3];
    Real axis[2, 3];
  equation
    (position, orientation, anchor, axis) = MultiBodyLie.QuaternionKinematics.treePose(
      {0, 1, 1}, {{2, 0, 0}, {0, 2, 0}}, {{1, 0, 0, 0}, {1, 0, 0, 0}},
      {{0.5, 0, 0}, {0, 0, 0}}, {{0, 0, 1}, {0, 1, 0}},
      {acos(0), time}, {0, time}, {1, 2, 3}, {2, 0, 0, 0});
    assert(max(abs(position[2, :] - {3.5, 1.5, 3})) < 1e-12,
      "Rotating about an offset hinge must move the body origin");
    assert(max(abs(anchor[1, :] - {3.5, 2, 3})) < 1e-12,
      "The hinge anchor must be preserved during rotation");
    assert(max(abs(position[3, :] - {1, 4, 3})) < 1e-12 and
      max(abs(axis[2, :] - {0, 1, 0})) < 1e-12,
      "A sibling hinge must use the free root frame and its own reference angle");
  end QuaternionTreePose;

  model Suite "Uniform, point and absent gravity; residue; tree dynamics; contact"
    FreeFall uniform;
    FreeFall uniformDown(n={0,0,-1});
    FreeFall point(gravityType=MultiBodyLie.Types.GravityTypes.PointGravity,r_start={7.0e6,1.0e5,-2.0e5});
    FreeFall none(gravityType=MultiBodyLie.Types.GravityTypes.NoGravity);
    QuaternionTreePose quaternionTree;
    HalfTurnResidue residue;
    FloatingTree tree;
    SparseTreeInertia sparseInertia;
    DampedFloatingStep floatingStep;
    GroundSphere sphere;
    annotation(experiment(StartTime=0,StopTime=0.1,Interval=0.002,Tolerance=1e-8));
  end Suite;
end MultiBodyLieTests;
