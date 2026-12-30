within Rumoca.Tests;
package CollisionTests "Collision scene tables, the plane-sphere pair and the shared contact force law"
  model RelativePointJacobians "Preserve the ground signs and cancel shared motion in self-contact"
    function contactJacobiansAt
      input Integer first;
      input Real point[3];
      output Real linear[3,7];
      output Real angular[3,7];
    algorithm
      (linear,angular) := Collision.PyramidalContact.relativePointJacobians(
        first,3,7,{0,1,2},{0,1,7},{0,6,1},{0,0,1},zeros(3,3),
        {identity(3),identity(3),identity(3)},[0,0,0],[0,0,1],point);
    end contactJacobiansAt;
    Real groundLinear[3,7];
    Real groundAngular[3,7];
    Real fixedLinear[3,7];
    Real fixedAngular[3,7];
    Real relativeLinear[3,7];
    Real relativeAngular[3,7];
  equation
    (groundLinear,groundAngular) = contactJacobiansAt(0,{time,0,0});
    (fixedLinear,fixedAngular) = contactJacobiansAt(1,{time,0,0});
    (relativeLinear,relativeAngular) = contactJacobiansAt(2,{time,0,0});
    assert(max(abs(groundLinear-fixedLinear)) == 0 and
      max(abs(groundAngular-fixedAngular)) == 0 and
      max(abs(groundLinear[:,1:3]-identity(3))) == 0,
      "The fixed world index or fixed world body leaves the moving Jacobian unchanged");
    assert(max(abs(relativeLinear[:,1:6])) == 0 and max(abs(relativeAngular[:,1:6])) == 0 and
      max(abs(relativeLinear[:,7]-{0,time,0})) == 0 and max(abs(relativeAngular[:,7]-{0,0,1})) == 0,
      "Relative contact keeps the hinge motion and cancels the shared base motion");
  end RelativePointJacobians;

  model PaddedConstraintPrefix "Ignore inactive padding without changing the coupled solution"
    import Constraints = Rumoca.Collision.UnilateralSolver;
    constant Real mass[2,2]=[2,0.25;0.25,3];
    constant Real jacobian[4,2]=[1,0;0,1;0,0;0,0];
    constant Real regularization[4]={0.2,0.3,1,1};
    constant Real frictionLimit[4]={0,0.3,0,0};
    Real free[2]={-0.5+time,-1-time};
    Real full[2];
    Real compact[2];
    Real retained[2];
    Real unconstrained[2];
    discrete Real warm[2];
    discrete Real warmPrefix[2];
    discrete Real warmForce[4];
    discrete Real prefixForce[4];
    Boolean warmConverged;
    Boolean prefixConverged;
    Integer warmSteps;
    Integer prefixSteps;
  equation
    (full,,)=Constraints.solve(mass,jacobian,regularization,{0.1,0,0,0},free,
      frictionLimit=frictionLimit,scaledTolerance=1e-13);
    (compact,)=Constraints.solveAccelerationPrefix(mass,jacobian,regularization,
      {0.1,0,0,0},free,2,compactCapacity=2,frictionLimit=frictionLimit,scaledTolerance=1e-13);
    (retained,)=Constraints.solveAccelerationPrefix(mass,jacobian,regularization,
      {0.1,0,0,0},free,2,compactCapacity=1,frictionLimit=frictionLimit,scaledTolerance=1e-13);
    (unconstrained,)=Constraints.solveAccelerationPrefix(mass,zeros(4,2),
      ones(4),zeros(4),free,0);
    // The convergence flag and the step count are discrete-valued, so the
    // warm-started solves run at initialization and at sample events
    // (MLS 3.7 §3.8.5).
    when {initial(), sample(0.05, 0.05)} then
      (warm,warmForce,warmConverged,warmSteps) = Constraints.solveWithStatistics(
        mass,jacobian,regularization,{0.1,0,0,0},free,frictionLimit=frictionLimit,
        warmAcceleration={0.2,0.3},scaledTolerance=1e-13);
      (warmPrefix,prefixForce,prefixConverged,prefixSteps) = Constraints.solveWithStatistics(
        mass,jacobian,regularization,{0.1,0,0,0},free,frictionLimit=frictionLimit,
        warmAcceleration={0.2,0.3},scaledTolerance=1e-13,activeRows=2);
    end when;
    assert(max(abs(compact-full)) < 1e-12 and
      max(abs(retained-full)) < 1e-12,"Both capacity routes must solve the same contact problem");
    assert(max(abs(unconstrained-free)) == 0,
      "An empty constraint prefix leaves the free acceleration intact");
    assert(max(abs(warm-warmPrefix)) < 1e-12 and max(abs(warmForce-prefixForce)) < 1e-12
      and warmConverged == prefixConverged and warmSteps == prefixSteps,
      "The active prefix preserves Newton results and the warm-start decision");
  end PaddedConstraintPrefix;

  model FiniteConvexGap "Separation, overlap and tilted edge contact under the same query"
    import Rumoca.Collision.ConvexPolytope;
    constant Real c = sqrt(2) / 2;
    constant Real rotation[3, 3] = [c, -c, 0; c, c, 0; 0, 0, 1];

    function check
      input Real center[3];
      input Real orientation[3, 3];
      input Real halfExtent[3];
      input Real expectedGap;
      input Real expectedNormal[3];
      output Boolean passed;
    protected
      Real gap;
      Real pointA[3];
      Real pointB[3];
      Real normal[3];
      Boolean converged;
    algorithm
      (gap, pointA, pointB, normal, converged) := ConvexPolytope.signedDistance(
        ConvexPolytope.boxVertices(zeros(3), identity(3), fill(0.5, 3)),
        ConvexPolytope.boxVertices(center, orientation, halfExtent), -center);
      assert(converged and abs(gap - expectedGap) < 1e-10, "Convex gap must match the analytical value");
      assert(max(abs(pointA - pointB - gap * normal)) < 1e-10, "Convex witness difference must realize the gap");
      assert(max(abs(normal - expectedNormal)) < 1e-10, "Convex normal must point from B to A");
      passed := true;
    end check;
    function checkContactCertificate
      output Boolean passed;
    protected
      Real gap;
      Real pointA[3];
      Real pointB[3];
      Real normal[3];
      Boolean converged;
      Real boxA[8, 3];
      Real boxB[8, 3];
    algorithm
      boxA := ConvexPolytope.boxVertices(zeros(3), identity(3), fill(0.5, 3));
      boxB := ConvexPolytope.boxVertices({1.5, 1.7, 0.2}, identity(3), fill(0.5, 3));
      (gap, pointA, pointB, normal, converged) := ConvexPolytope.contact(boxA, boxB, {-1.5, -1.7, -0.2});
      assert(converged and gap > 0 and gap <= sqrt(0.5^2 + 0.7^2) + 1e-12,
        "Contact query must certify separation with a conservative bound");
      boxB := ConvexPolytope.boxVertices({0.75, 0, 0}, identity(3), fill(0.5, 3));
      (gap, pointA, pointB, normal, converged) := ConvexPolytope.contact(boxA, boxB, {-0.75, 0, 0});
      assert(converged and abs(gap + 0.25) < 1e-10 and max(abs(pointA - pointB - gap * normal)) < 1e-10,
        "Contact query must retain penetration depth and both witnesses");
      passed := true;
    end checkContactCertificate;
    function checkVertexPrefixes
      output Boolean passed;
    protected
      Real gap;
      Real pointA[3];
      Real pointB[3];
      Real normal[3];
      Boolean converged;
      Real verticesA[9,3];
      Real verticesB[10,3];
    algorithm
      verticesA := cat(1, ConvexPolytope.boxVertices(zeros(3), identity(3), fill(0.5,3)), {{10,0,0}});
      verticesB := cat(1, ConvexPolytope.boxVertices({0.75,0,0}, identity(3), fill(0.5,3)),
        {{-10,0,0},{10,0,0}});
      (gap,pointA,pointB,normal,converged,,) := ConvexPolytope.signedDistanceWithFeatures(
        verticesA,verticesB,{-0.75,0,0},vertexCountA=8,vertexCountB=8);
      assert(converged and abs(gap+0.25)<1e-10 and
        max(abs(pointA-pointB-gap*normal))<1e-10, "Inactive vertices must not affect penetration witnesses");
      passed := true;
    end checkVertexPrefixes;
    function checkShallowContact
      output Boolean passed;
    protected
      constant Real depth = 2e-7;
      constant Real tangent[3] = {cos(0.01), 0, -sin(0.01)};
      constant Real outward[3] = {sin(0.01), 0, cos(0.01)};
      constant Real tetrahedron[4, 3] = {
        -0.003 * tangent + {0, -0.3, 0} + depth * outward,
         0.001 * tangent + {0, -0.3, 0} + depth * outward,
         0.0015 * tangent + {0, 0.3, 0} + depth * outward,
         {0, 0.018, 0} - 0.01 * outward};
      Real gap;
      Real pointA[3];
      Real pointB[3];
      Real normal[3];
      Boolean converged;
    algorithm
      (gap, pointA, pointB, normal, converged) := ConvexPolytope.contact(
        tetrahedron, zeros(1, 3), {1e-6, 0.0375, 0.0022}, tolerance = 1e-12);
      assert(converged and abs(gap + depth) < 1e-12,
        "EPA must certify a shallow contact on the interior of a long triangle");
      assert(max(abs(normal + outward)) < 1e-12 and
        max(abs(pointA - pointB - gap * normal)) < 1e-12,
        "The plane direction and witness points must realize the shallow contact");
      passed := true;
    end checkShallowContact;
  initial algorithm
    assert(check({1.5, 0.3, 0.2}, identity(3), fill(0.5, 3), 0.5, {-1, 0, 0}),
      "Separated axis-aligned boxes");
    assert(check({0.75, 0, 0}, identity(3), fill(0.5, 3), -0.25, {-1, 0, 0}),
      "Penetrating axis-aligned boxes");
    assert(check({0.6, 0.6, 0.1}, rotation, {0.2, 0.2, 0.25}, 0.2 * c - 0.2, {-c, -c, 0}),
      "Rotated boxes contacting across a corner");
    assert(checkContactCertificate(), "Contact-only query certificates");
    assert(checkVertexPrefixes(), "Active vertex prefixes define the collision hulls");
    assert(checkShallowContact(), "Shallow interior triangle penetration");
  end FiniteConvexGap;

  model FiniteFeatureClip "Clip an edge and a face against a finite reference face"
    Real elapsed(start = 0, fixed = true);
    function check
      output Boolean passed;
    protected
      constant Real square[4, 3] = [-1, -1, 0; 1, -1, 0; 1, 1, 0; -1, 1, 0];
      Real a[4, 3];
      Real b[4, 3];
      Real gaps[4];
      Integer count;
    algorithm
      (a, b, gaps, count) := Rumoca.Collision.ConvexManifold.clip(
        square, 4, [-2, 0.2, -0.25; 2, 0.2, -0.25], 2, {0, 0, 1});
      assert(count == 2 and abs(min(b[1:2,1]) + 1) < 1e-12 and abs(max(b[1:2,1]) - 1) < 1e-12,
        "Clip the segment to the two finite-face intersections");
      assert(max(abs(a[1:2,3])) < 1e-12 and max(abs(b[1:2,3] .+ 0.25)) < 1e-12,
        "Pair each incident vertex with its reference witness");
      assert(max(abs(gaps[1:2] .+ 0.25)) < 1e-12, "Each pair carries its own penetration gap");
      (a, b, gaps, count) := Rumoca.Collision.ConvexManifold.clip(
        square, 4, [0, -0.4, -0.25; 2, -0.4, -0.25; 2, 0.4, -0.25; 0, 0.4, -0.25],
        4, {0, 0, 1});
      assert(count == 4 and abs(min(b[:,1])) < 1e-12 and abs(max(b[:,1]) - 1) < 1e-12 and
        abs(min(b[:,2]) + 0.4) < 1e-12 and abs(max(b[:,2]) - 0.4) < 1e-12,
        "Clip the incident polygon to the finite overlap");
      // A tilted hexagon inside the face: keep MuJoCo's searched quadrilateral, each corner with its own gap.
      (a, b, gaps, count) := Rumoca.Collision.ConvexManifold.clip(
        2 * square, 4, [0.5, 0, -0.3; 0.25, 0.4, -0.275; -0.25, 0.45, -0.225;
        -0.5, 0, -0.2; -0.2, -0.4, -0.23; 0.3, -0.35, -0.28], 6, {0, 0, 1});
      // Each clipping plane rotates the polygon by one vertex, as in MuJoCo, so the search starts at the fifth.
      assert(count == 4 and max(abs(b[:,1:2] - [-0.2, -0.4; 0.5, 0; 0.25, 0.4; -0.25, 0.45])) < 1e-12,
        "Keep the quadrilateral MuJoCo's corner search grows");
      assert(max(abs(gaps - {-0.23, -0.3, -0.275, -0.225})) < 1e-12 and max(abs(a[:,3])) < 1e-12,
        "Each corner keeps its own gap to the reference plane");
      (a, b, gaps, count) := Rumoca.Collision.ConvexManifold.clip(
        square, 4, [0, -0.4, -0.25; 2, -0.4, 0.1; 2, 0.4, 0.1; 0, 0.4, -0.25], 4, {0, 0, 1});
      assert(count == 4 and max(gaps) <= 1e-12 and max(abs(b[:,1])) <= 1 + 1e-12,
        "Drop the part of the incident face above the reference plane");
      passed := true;
    end check;
  initial algorithm
    assert(check(), "Finite contact feature clipping");
  equation
    der(elapsed) = 1;
    annotation(experiment(StopTime = 0.01, Interval = 0.01));
  end FiniteFeatureClip;

  model FiniteBoxHullManifold "Recover a four-corner face manifold and certify a separated hull"
    Real elapsed(start = 0, fixed = true);
    function check
      input Real center[3];
      input Integer expectedCount;
      output Boolean passed;
    protected
      constant Integer faces[6,4] = [1,5,7,3; 6,2,4,8; 6,5,1,2; 4,3,7,8; 2,1,3,4; 5,6,8,7];
      constant Real normals[6,3] = [1,0,0; -1,0,0; 0,1,0; 0,-1,0; 0,0,1; 0,0,-1];
      Real points[4,3];
      Real normal[3];
      Real gap;
      Real gaps[4];
      Integer count;
      Boolean converged;
    algorithm
      (points, normal, gap, count, converged, gaps) := Rumoca.Collision.ConvexManifold.boxHull(
        zeros(3), identity(3), fill(0.5,3), center,
        Rumoca.Collision.ConvexPolytope.boxVertices(center,identity(3),fill(0.5,3)), faces, fill(4,6), normals);
      assert(converged and count == expectedCount, "Finite box and hull manifold has the expected contact count");
      if count > 0 then
        assert(abs(gap + 0.25) < 1e-10 and max(abs(gaps .+ 0.25)) < 1e-10 and max(abs(normal - {1,0,0})) < 1e-10 and
          max(abs(points[:,1] - fill(0.375,4))) < 1e-10 and min(points[:,2]) < -0.499 and max(points[:,2]) > 0.499 and
          min(points[:,3]) < -0.499 and max(points[:,3]) > 0.499, "Manifold spans the overlap of the two faces");
      else
        assert(gap > 0, "Separated finite hulls have a positive certificate");
      end if;
      passed := true;
    end check;
  initial algorithm
    assert(check({0.75,0,0}, 4), "Box and hull touch on two parallel faces");
    assert(check({1.50,0,0}, 0), "Box and hull are separated");
  equation
    der(elapsed) = 1;
    annotation(experiment(StopTime = 0.01, Interval = 0.01));
  end FiniteBoxHullManifold;

  model FiniteHeightField "Geometric contact with a raised cell and both finite bounds"
    Real elapsed(start = 0, fixed = true);
    function check
      input Real center[3];
      input Integer expectedCount;
      output Boolean passed;
    protected
      Real point[4, 3];
      Real normal[4, 3];
      Real gap[4];
      Integer count;
      Boolean converged;
    algorithm
      (point, normal, gap, count, converged) := Rumoca.Collision.HeightField.contacts(
        Rumoca.Collision.ConvexPolytope.boxVertices(center, identity(3), {0.1, 0.08, 0.1}),
        center, fill(0.5, 2, 2), {1, 1}, 0.1, 0.4, 4);
      assert(converged and count == expectedCount, "Heightfield prism contact count differs from the expected count");
      if count > 0 then
        assert(abs(gap[1] + 0.06) < 1e-10 and abs(point[1,3] - 0.02) < 1e-10 and
          max(abs(normal[1,:] - {0, 0, 1})) < 1e-10, "Heightfield contact must agree with the raised plane");
      end if;
      passed := true;
    end check;
  initial algorithm
    assert(check({-0.35, 0.35, 0.09}, 1), "Box overlaps one terrain triangle");
    assert(check({-0.35, 0.35, 0.25}, 0), "Box clears the terrain surface");
    assert(check({-1.2, 0.35, 0.09}, 0), "Box clears the finite horizontal bounds");
  equation
    der(elapsed) = 1;
    annotation(experiment(StopTime = 0.01, Interval = 0.01));
  end FiniteHeightField;

  model RegularizedContactBalance "Compare the contact equations and portable Newton solver"
    parameter Real mass[4, 4] = diagonal({2, 3, 1, 4});
    parameter Real jacobian[3, 4] = {{1, 0.5, 0, 0}, {0, 1, 0, 0}, {0, 0, 1, 0}};
    parameter Real reference[3] = {0.4, 1, 0};
    parameter Real regularization[3] = {0.2, 0.4, 0.5};
    parameter Real frictionLimit[3] = {0, 0, 0.3};
    Real freeAcceleration[4] = {-2, 5 / 3, time - 1, 0.25};
    Rumoca.Collision.RegularizedContactProblem problem(
      final dofs = 4, final rows = 3, mass = mass, jacobian = jacobian,
      reference = reference, regularization = regularization,
      frictionLimit = frictionLimit, freeAcceleration = freeAcceleration);
    Real acceleration[4];
    Real force[3];
    Real convergence;
    Real friction = noEvent(max(-0.3, min(0.3, (1 - time) / 1.5)));
  protected
    function portableSolution
      input Real mass[4, 4];
      input Real jacobian[3, 4];
      input Real reference[3];
      input Real regularization[3];
      input Real frictionLimit[3];
      input Real freeAcceleration[4];
      output Real acceleration[4];
      output Real force[3];
      output Real convergence;
    protected
      Boolean converged;
    algorithm
      (acceleration, force, converged) := Rumoca.Collision.UnilateralSolver.solve(
        mass, jacobian, regularization, reference, freeAcceleration,
        frictionLimit = frictionLimit, scaledTolerance = 1e-13);
      convergence := if converged then 1 else 0;
    end portableSolution;
  equation
    (acceleration, force, convergence) = portableSolution(
      mass, jacobian, reference, regularization, frictionLimit, freeAcceleration);
    assert(convergence > 0.5, "The portable contact solver must converge");
    assert(max(abs(problem.acceleration - {-1, 2, time - 1 + friction, 0.25})) < 1e-8,
      "The contact equations must give the analytical acceleration");
    assert(max(abs(problem.force - {2, 0, friction})) < 1e-8,
      "The contact equations must give the analytical constraint forces");
    assert(max(abs(problem.acceleration - acceleration)) < 1e-8 and
      max(abs(problem.force - force)) < 1e-8,
      "The portable contact solver must agree with the contact equations");
    annotation(experiment(StopTime = 2, Interval = 0.05));
  end RegularizedContactBalance;

  model PlaneSphereAgainstGroundWrench "The plane-sphere pair with the shared force law gives the force and torque of Contact.groundWrench"
    import Rumoca.MultiBodyLie.Collision;
    parameter Real r0[3](each unit="m")={0.4,-0.3,-0.02} "Origin of the owning frame, world";
    parameter Real T[3,3]=MultiBodyLie.Frames.axesRotationsT({1,2,3},{0.2,-0.3,0.5})
      "World-to-frame rotation of a tilted body";
    parameter Real w[3](each unit="rad/s")={0.7,-1.1,0.4} "Angular velocity, resolved in the frame";
    parameter Real v0[3](each unit="m/s")={0.03,-0.04,-0.05} "Velocity of the frame origin, world";
    parameter Real centre[1,3](each unit="m")={{0.02,-0.01,0.005}} "Sphere centre in the frame";
    parameter Real radius(unit="m")=0.012;
    parameter Collision.Material material(k=1e4,d=0.5,mu=0.8,eps=1e-4,v_eps=0.01);
    parameter Real lift(unit="m")=1 "Height added for the case that is clear of the ground";
    parameter Real planePoint[3](each unit="m")=zeros(3) "A point of the ground plane";
    parameter Real planeNormal[3]={0,0,1} "Normal of the ground plane";
    Real arm[3](each unit="m") "Sphere centre relative to the frame origin, world axes";
    Collision.ContactPoint point "The pair's one contact point";
    Collision.ContactPoint pointClear "The same sphere lifted clear of the ground";
    Real v[3](each unit="m/s") "Velocity of the witness point, world";
    Real f[3](each unit="N");
    Real tau[3](each unit="N.m");
    Real fClear[3](each unit="N");
    Real fGround[3](each unit="N");
    Real tauGround[3](each unit="N.m");
    Real fGroundClear[3](each unit="N");
    Real tauGroundClear[3](each unit="N.m");
  equation
    arm=transpose(T)*centre[1,:];
    point=Collision.planeSphere(planePoint,planeNormal,r0,arm,radius);
    pointClear=Collision.planeSphere(planePoint,planeNormal,r0+{0,0,lift},arm,radius);
    v=v0+cross(transpose(T)*w,point.armA);
    f=Collision.contactForce(point,v,material);
    tau=cross(point.armA,f);
    fClear=Collision.contactForce(pointClear,v,material);
    (fGround,tauGround)=MultiBodyLie.Contact.groundWrench(r0,T,w,v0,centre,{radius},
      material.k,material.d,material.mu,material.eps,material.v_eps);
    (fGroundClear,tauGroundClear)=MultiBodyLie.Contact.groundWrench(r0+{0,0,lift},T,w,v0,centre,{radius},
      material.k,material.d,material.mu,material.eps,material.v_eps);
    assert(point.gap<0 and fGround[3]>1,"The fixture must press the sphere into the ground");
    for i in 1:3 loop
      assert(abs(f[i]-fGround[i])<=0,"The shared force law must give exactly the ground wrench's force on this fixture");
      assert(abs(tau[i]-tauGround[i])<=0,"The moment of the shared law's force must be exactly the ground wrench's torque on this fixture");
      assert(abs(fClear[i])<=0 and abs(fGroundClear[i])<=0 and abs(tauGroundClear[i])<=0,
        "A sphere clear of the ground carries exactly no force on either path");
      assert(abs(point.armB[i]+point.gap*point.n[i]-(r0[i]+point.armA[i]))<1e-15,
        "The witness point on the plane is the foot of the sphere's point");
    end for;
  end PlaneSphereAgainstGroundWrench;

  model SoleAgainstGroundWrench "Four sole spheres through the scene tables give the force and torque of Contact.groundWrench"
    import Rumoca.MultiBodyLie.Collision;
    parameter Real footLength(unit="m")=0.07;
    parameter Real footWidth(unit="m")=0.04;
    parameter Real radius(unit="m")=0.003;
    parameter Real centre[4,3](each unit="m")={{-footLength/2,-footWidth/2,0},{-footLength/2,footWidth/2,0},
      {footLength/2,-footWidth/2,0},{footLength/2,footWidth/2,0}} "Sole sphere centres in the foot frame";
    parameter Collision.Material material(k=1e4,d=0.5,mu=0.8,eps=1e-4,v_eps=0.01);
    parameter Collision.ShapeKind kind[4]=fill(Collision.ShapeKind.Sphere,4) "The sole as a table of spheres";
    parameter Real size[4,3](each unit="m")={{radius,0,0} for i in 1:4};
    parameter Collision.ShapeKind groundKind[1]={Collision.ShapeKind.Plane} "The world: the ground plane";
    parameter Real groundR[1,3](each unit="m")=zeros(1,3);
    parameter Real groundT[1,3,3]={identity(3)};
    parameter Boolean collides[1,1]={{true}};
    parameter Real r0[3](each unit="m")={0.1,0.2,0.004} "Foot frame origin, world: the heel side is pressed in, the toe side is clear";
    parameter Real T[3,3]=MultiBodyLie.Frames.axesRotationsT({1,2,3},{0.05,0.12,-0.4}) "World-to-foot rotation";
    parameter Real w[3](each unit="rad/s")={0.3,-0.9,0.2};
    parameter Real v0[3](each unit="m/s")={0.05,0.02,-0.03};
    Real f[3](each unit="N");
    Real tau[3](each unit="N.m");
    Real fGround[3](each unit="N");
    Real tauGround[3](each unit="N.m");
  equation
    (f,tau)=Collision.sceneWrench(r0,T,w,v0,kind,centre,{identity(3) for i in 1:4},size,ones(4),ones(4),groundKind,groundR,groundT,{1},{1},
      {material.k},{material.d},{material.mu},{material.eps},{material.v_eps},collides);
    (fGround,tauGround)=MultiBodyLie.Contact.groundWrench(r0,T,w,v0,centre,fill(radius,4),
      material.k,material.d,material.mu,material.eps,material.v_eps);
    assert(fGround[3]>0.1,"The fixture must press part of the sole into the ground");
    for i in 1:3 loop
      assert(abs(f[i]-fGround[i])<=0,"The scene tables must give exactly the ground wrench's force on this fixture");
      assert(abs(tau[i]-tauGround[i])<=0,"The scene tables must give exactly the ground wrench's torque on this fixture");
    end for;
  end SoleAgainstGroundWrench;

  model CapsuleAndBoxAgainstGroundWrench "A capsule and a box through the scene tables give the ground wrench of their end spheres and corners, to rounding"
    import Rumoca.MultiBodyLie.Collision;
    parameter Collision.Material material(k=1e4,d=0.5,mu=0.8,eps=1e-4,v_eps=0.01);
    parameter Real capsuleR[3](each unit="m")={0.03,-0.01,0.002} "Capsule centre in the body frame";
    parameter Real capsuleT[3,3]=MultiBodyLie.Frames.axesRotationsT({3,2,1},{0.6,0.15,0}) "Body-to-capsule rotation";
    parameter Real capsuleRadius(unit="m")=0.004;
    parameter Real capsuleHalf(unit="m")=0.02;
    parameter Real boxR[3](each unit="m")={-0.02,0.015,0.004} "Box centre in the body frame";
    parameter Real boxT[3,3]=MultiBodyLie.Frames.axesRotationsT({1,2,3},{0.1,-0.2,0.7}) "Body-to-box rotation";
    parameter Real boxHalf[3](each unit="m")={0.012,0.008,0.005};
    parameter Real r0[3](each unit="m")={0.1,0.2,-0.004} "Body frame origin, world";
    parameter Real T[3,3]=MultiBodyLie.Frames.axesRotationsT({1,2,3},{0.04,-0.07,0.9}) "World-to-body rotation";
    parameter Real w[3](each unit="rad/s")={0.4,0.6,-0.3};
    parameter Real v0[3](each unit="m/s")={-0.02,0.05,-0.04};
    parameter Real spheres[10,3](each unit="m")={
      capsuleR-capsuleHalf*capsuleT[1,:],
      capsuleR+capsuleHalf*capsuleT[1,:],
      boxR+transpose(boxT)*{-boxHalf[1],-boxHalf[2],-boxHalf[3]},
      boxR+transpose(boxT)*{-boxHalf[1],-boxHalf[2],boxHalf[3]},
      boxR+transpose(boxT)*{-boxHalf[1],boxHalf[2],-boxHalf[3]},
      boxR+transpose(boxT)*{-boxHalf[1],boxHalf[2],boxHalf[3]},
      boxR+transpose(boxT)*{boxHalf[1],-boxHalf[2],-boxHalf[3]},
      boxR+transpose(boxT)*{boxHalf[1],-boxHalf[2],boxHalf[3]},
      boxR+transpose(boxT)*{boxHalf[1],boxHalf[2],-boxHalf[3]},
      boxR+transpose(boxT)*{boxHalf[1],boxHalf[2],boxHalf[3]}}
      "The two capsule ends, then the eight box corners, in the body frame, written out independently";
    Real f[3](each unit="N");
    Real tau[3](each unit="N.m");
    Real fGround[3](each unit="N");
    Real tauGround[3](each unit="N.m");
    Real fCapsule[3](each unit="N") "The capsule's two end spheres alone";
    Real tauCapsule[3](each unit="N.m");
    Real fBox[3](each unit="N") "The box's eight corners alone";
    Real tauBox[3](each unit="N.m");
  equation
    (f,tau)=Collision.sceneWrench(r0,T,w,v0,{Collision.ShapeKind.Capsule,Collision.ShapeKind.Box},{capsuleR,boxR},
      {capsuleT,boxT},{{capsuleRadius,capsuleHalf,0},boxHalf},{1,1},{1,1},{Collision.ShapeKind.Plane},zeros(1,3),
      {identity(3)},{1},{1},{material.k},{material.d},{material.mu},{material.eps},{material.v_eps},{{true}});
    (fGround,tauGround)=MultiBodyLie.Contact.groundWrench(r0,T,w,v0,spheres,cat(1,fill(capsuleRadius,2),zeros(8)),
      material.k,material.d,material.mu,material.eps,material.v_eps);
    (fCapsule,tauCapsule)=MultiBodyLie.Contact.groundWrench(r0,T,w,v0,spheres[1:2,:],fill(capsuleRadius,2),
      material.k,material.d,material.mu,material.eps,material.v_eps);
    (fBox,tauBox)=MultiBodyLie.Contact.groundWrench(r0,T,w,v0,spheres[3:10,:],zeros(8),
      material.k,material.d,material.mu,material.eps,material.v_eps);
    assert(fCapsule[3]>0.1 and fBox[3]>0.1,"The fixture must press both shapes into the ground");
    for i in 1:3 loop
      // The sphere centres are computed twice, here and in the library, so the comparison is to rounding.
      assert(abs(f[i]-fGround[i])<1e-12*max(1,abs(fGround[i])),"The capsule and box must give the ground wrench's force of their end spheres and corners");
      assert(abs(tau[i]-tauGround[i])<1e-12*max(1,abs(tauGround[i])),"The capsule and box must give the ground wrench's torque of their end spheres and corners");
      assert(abs(fCapsule[i]+fBox[i]-fGround[i])<1e-12*max(1,abs(fGround[i])),"The two shapes' forces add up");
    end for;
  end CapsuleAndBoxAgainstGroundWrench;

  model FallingBodies "A body with a BodyShapes table moves as the same body with a GroundContactBody"
    import Rumoca.MultiBodyLie.Collision;
    parameter Real radius(unit="m")=0.01;
    parameter Real centre[2,3](each unit="m")={{0.02,0,0},{-0.02,0.01,0}};
    inner MultiBodyLie.World world(n={0,0,-1},enableAnimation=false);
    inner Simulation.Robotics.Scene scene(k={1e4});
    MultiBodyLie.Parts.Body table(m=0.2,r_CM={0.001,0.002,0},I_11=1e-4,I_22=2e-4,I_33=1.5e-4,
      r_0(start={0,0,0.02},each fixed=true),v_0(start={0.1,0,0},each fixed=true),
      angles_fixed=true,w_0_fixed=true,w_0_start={0.5,-0.2,0.1});
    MultiBodyLie.Parts.Body spheres(m=0.2,r_CM={0.001,0.002,0},I_11=1e-4,I_22=2e-4,I_33=1.5e-4,
      r_0(start={0,0,0.02},each fixed=true),v_0(start={0.1,0,0},each fixed=true),
      angles_fixed=true,w_0_fixed=true,w_0_start={0.5,-0.2,0.1});
    Simulation.Robotics.BodyShapes shapes(n=2,r=centre,size={{radius,0,0} for i in 1:2});
    MultiBodyLie.Contact.GroundContactBody ground(n=2,centre=centre,radius=fill(radius,2),k=1e4);
  equation
    connect(table.frame_a,shapes.frame_a);
    connect(spheres.frame_a,ground.frame_a);
    shapes.v0=table.v_0;
    ground.v0=spheres.v_0;
    for i in 1:3 loop
      assert(abs(table.r_0[i]-spheres.r_0[i])<1e-9,"The two bodies must stay at the same position");
      assert(abs(shapes.f[i]-ground.f[i])<1e-6*max(1,abs(ground.f[i])),"The two contact models must apply the same force");
    end for;
  end FallingBodies;

  model SpherePairs "A sphere against a sphere, a capsule and a box: analytic gaps, normals and witness points, and a balanced pair of wrenches"
    import Rumoca.MultiBodyLie.Collision;
    parameter Real originA[3](each unit="m")={1024,-2048,512} "Frame of the sphere, far from the world origin";
    parameter Real offset[3](each unit="m")={0.25,0.125,-0.1875}
      "From the sphere's frame to the other shape's frame; binary fractions, so originA+offset rounds nothing";
    parameter Real centreA[3](each unit="m")={0.01,0.02,-0.01} "Sphere centre in its frame, world axes";
    parameter Real radiusA(unit="m")=0.03;
    parameter Real radiusB(unit="m")=0.02 "Radius of the other sphere and of the capsule";
    parameter Real dir[3]={2,-1,2}/3 "Unit vector from the sphere towards the other sphere";
    parameter Real axis[3]={1,2,2}/3 "Unit vector along the capsule";
    parameter Real side[3]={2,1,-2}/3 "Unit vector across the capsule";
    parameter Real halfLength(unit="m")=0.05 "Half length of the capsule";
    parameter Real TB[3,3]=MultiBodyLie.Frames.axesRotationsT({1,2,3},{0.2,-0.3,0.5}) "World-to-box rotation";
    parameter Real halfB[3](each unit="m")={0.05,0.03,0.02} "Half extents of the box";
    parameter Real centreB[3](each unit="m")={0.02,-0.01,0.03} "Middle of the capsule, and centre of the box, in their frame";
    parameter Collision.Material material(k=1e4,d=0.5,mu=0.8,eps=1e-4,v_eps=0.01);
    parameter Real vA[3](each unit="m/s")={0.03,-0.04,-0.05};
    parameter Real wA[3](each unit="rad/s")={0.7,-1.1,0.4};
    parameter Real vB[3](each unit="m/s")={-0.02,0.01,0.06};
    parameter Real wB[3](each unit="rad/s")={-0.3,0.9,0.2};
    Real originB[3](each unit="m") "Frame of the other shape";
    Real L(unit="m") "Distance that shrinks with time and stays positive: separated, touching, then overlapping";
    Collision.ContactPoint spheres "Sphere a against sphere b";
    Collision.ContactPoint spheresFlipped "Sphere b against sphere a";
    Collision.ContactPoint beside "Sphere beside the capsule's segment";
    Collision.ContactPoint beyond "Sphere beyond the end of the capsule's segment";
    Collision.ContactPoint onFace "Sphere over a face of the box";
    Collision.ContactPoint onCorner "Sphere off a corner of the box";
    Collision.ContactPoint edge "Centre outside the +x and -y faces";
    Collision.ContactPoint tied "Centre on both +x and +y faces";
    parameter Real tiny(unit="m")=1e-200 "Scale at which a squared offset underflows";
    Collision.ContactPoint tinyEdge "The same edge normal at a very small scale";
    Collision.ContactPoint inside "Sphere centre inside the box, nearest its +x face";
    Real fA[3](each unit="N");
    Real tauA[3](each unit="N.m");
    Real fB[3](each unit="N");
    Real tauB[3](each unit="N.m");
    Real moment[3](each unit="N.m") "Total moment of the pair about the origin of a's frame";
  equation
    originB=originA+offset;
    // From 0.08 m towards 0.04 m: the gap L - 0.05 passes zero near 0.14 s, and L stays positive at every time.
    L=0.04+0.04*exp(-10*time);
    spheres=Collision.sphereSphere(originA,centreA,radiusA,originB,centreA+L*dir-offset,radiusB);
    spheresFlipped=Collision.sphereSphere(originB,centreA+L*dir-offset,radiusB,originA,centreA,radiusA);
    // The capsule's middle is placed so that the sphere centre is at 0.02 m, then 0.09 m, along its axis and L across it.
    beside=Collision.sphereCapsule(originA,centreA,radiusA,originB,centreA-0.02*axis-L*side-offset,axis,halfLength,radiusB);
    beyond=Collision.sphereCapsule(originA,centreA,radiusA,originB,centreA-0.09*axis-L*side-offset,axis,halfLength,radiusB);
    // The box's centre is placed so that the sphere centre is at the given point of the box frame.
    edge=Collision.sphereBox({0.625,-0.75,0.25},zeros(3),radiusA,zeros(3),zeros(3),identity(3),fill(0.5,3));
    tied=Collision.sphereBox({0.5,0.5,0.25},zeros(3),radiusA,zeros(3),zeros(3),identity(3),fill(0.5,3));
    tinyEdge=Collision.sphereBox(tiny*{2,-3,0},zeros(3),tiny,zeros(3),zeros(3),identity(3),fill(tiny,3));
    assert(abs(tinyEdge.gap/tiny+1-sqrt(5.0))<1e-12 and max(abs(tinyEdge.n-{1,-2,0}/sqrt(5.0)))<1e-12 and
      max(abs(tinyEdge.armA/tiny+tinyEdge.n))<1e-12 and max(abs(tinyEdge.armB/tiny-{1,-1,0}))<1e-12,
      "Scaling the box cannot erase an edge normal");
    assert(abs(edge.gap + radiusA - sqrt(5.0)/8)<1e-12 and
      max(abs(edge.n-{1,-2,0}/sqrt(5.0)))<1e-12 and max(abs(edge.armB-{0.5,-0.5,0.25}))<1e-12,
      "Edge contact uses the nearest point on the edge");
    assert(abs(tied.gap+radiusA)<1e-12 and max(abs(tied.n-{1,0,0}))<1e-12 and
      max(abs(tied.armB-{0.5,0.5,0.25}))<1e-12,"At a tied surface point the lower face axis wins");
    onFace=Collision.sphereBox(originA,centreA,radiusA,originB,centreA-transpose(TB)*{halfB[1]+L,0.01,0.005}-offset,TB,halfB);
    onCorner=Collision.sphereBox(originA,centreA,radiusA,originB,
      centreA-transpose(TB)*{halfB[1]+L,halfB[2]+2*L,halfB[3]+2*L}-offset,TB,halfB);
    inside=Collision.sphereBox(originA,centreA,radiusA,originB,centreA-transpose(TB)*{halfB[1]-0.004,0.001*time,0}-offset,TB,halfB);
    (fA,tauA,fB,tauB)=Collision.pairWrenches(spheres,vA,wA,vB,wB,material);
    moment=tauA+tauB+cross(originB-originA,fB);
    assert(abs(spheres.gap-(L-radiusA-radiusB))<1e-12,"Two spheres are apart by the distance of their centres less their radii");
    assert(abs(beside.gap-(L-radiusA-radiusB))<1e-12,"A sphere beside a capsule is apart by its distance from the axis less the radii");
    assert(abs(beyond.gap-(sqrt(L^2+0.04^2)-radiusA-radiusB))<1e-12,"A sphere beyond a capsule's end is apart by its distance from the end less the radii");
    assert(abs(onFace.gap-(L-radiusA))<1e-12,"A sphere over a box face is apart by its height over the face less its radius");
    assert(abs(onCorner.gap-(3*L-radiusA))<1e-12,"A sphere off a box corner is apart by its distance from the corner less its radius");
    assert(abs(inside.gap-(-0.004-radiusA))<1e-12,"A sphere centre inside a box overlaps by its depth under the nearest face and its radius");
    assert(time<0.16 or fA*spheres.n>1,"The spheres must press on each other at the end of the run");
    for i in 1:3 loop
      assert(abs(spheres.n[i]+dir[i])<1e-12,"The normal of two spheres runs from b to a along their centres");
      assert(abs(beside.n[i]-side[i])<1e-12,"The normal beside a capsule is across its axis");
      assert(abs(onFace.n[i]-TB[1,i])<1e-12,"The normal over a box face is the face's axis");
      assert(abs(onCorner.n[i]-(TB[1,i]+2*TB[2,i]+2*TB[3,i])/3)<1e-12,"The normal off a box corner runs from the corner to the sphere centre");
      assert(abs(inside.n[i]-TB[1,i])<1e-12,"The normal of a centre inside a box is the nearest face's axis");
      // The two witness points are apart by the gap along the normal, for every pair.
      assert(abs(spheres.armA[i]-spheres.armB[i]-offset[i]-spheres.gap*spheres.n[i])<1e-12,"sphere-sphere witness points");
      assert(abs(beside.armA[i]-beside.armB[i]-offset[i]-beside.gap*beside.n[i])<1e-12,"sphere-capsule witness points, beside");
      assert(abs(beyond.armA[i]-beyond.armB[i]-offset[i]-beyond.gap*beyond.n[i])<1e-12,"sphere-capsule witness points, beyond the end");
      assert(abs(onFace.armA[i]-onFace.armB[i]-offset[i]-onFace.gap*onFace.n[i])<1e-12,"sphere-box witness points, face");
      assert(abs(onCorner.armA[i]-onCorner.armB[i]-offset[i]-onCorner.gap*onCorner.n[i])<1e-12,"sphere-box witness points, corner");
      assert(abs(inside.armA[i]-inside.armB[i]-offset[i]-inside.gap*inside.n[i])<1e-12,"sphere-box witness points, inside");
      // Exchanging the shapes exchanges the witness points and turns the normal.
      assert(abs(spheresFlipped.n[i]+spheres.n[i])<1e-12 and abs(spheresFlipped.armA[i]-spheres.armB[i])<1e-12
        and abs(spheresFlipped.armB[i]-spheres.armA[i])<1e-12,"The pair with its shapes exchanged is the flipped point");
      assert(abs(fA[i]+fB[i])<=0,"The two forces of a pair are exactly opposite");
      assert(abs(moment[i])<1e-9*max(1,abs(fA*spheres.n)),"The two wrenches of a pair have no total moment");
    end for;
    assert(abs(spheresFlipped.gap-spheres.gap)<1e-12,"The gap does not depend on the order of the shapes");
  end SpherePairs;

  model CapsulePairs "Two capsules crossing, end to side, end to end and lying along each other: analytic gaps, normals and witness points"
    import Rumoca.MultiBodyLie.Collision;
    parameter Real originA[3](each unit="m")={1024,-2048,512} "Frame of capsule a, far from the world origin";
    parameter Real offset[3](each unit="m")={0.25,0.125,-0.1875}
      "From a's frame to b's frame; binary fractions, so originA+offset rounds nothing";
    parameter Real centreA[3](each unit="m")={0.01,0.02,-0.01} "Middle of a's segment in its frame, world axes";
    parameter Real halfA(unit="m")=0.1;
    parameter Real radiusA(unit="m")=0.02;
    parameter Real halfB(unit="m")=0.08;
    parameter Real radiusB(unit="m")=0.03;
    parameter Real x[3]={1,0,0};
    parameter Real z[3]={0,0,1};
    parameter Real slant[3]={0.6,0.8,0} "A unit vector in the horizontal plane, neither along nor across x";
    Real originB[3](each unit="m");
    Real L(unit="m") "Distance of the nearest points: separated, touching, then overlapping";
    Collision.ContactPoint crossing "a along x over b along the slant: both nearest points inside the segments";
    Collision.ContactPoint crossingFlipped "The same pair with the capsules exchanged";
    Collision.ContactPoint endToSide "a upright over b: a's lower end against b's side";
    Collision.ContactPoint endToEnd "a and b in one line: facing ends";
    Collision.ContactPoint along "a over b, both along x, overlapping";
  equation
    originB=originA+offset;
    // From 0.08 m towards 0.04 m: the gap L - 0.05 passes zero near 0.14 s, and L stays positive at every time.
    L=0.04+0.04*exp(-10*time);
    // b's middle is placed so that the nearest points are at 0.015 m on a and -0.025 m on b.
    crossing=Collision.capsuleCapsule(originA,centreA,x,halfA,radiusA,originB,centreA+{0.03,0.02,-L}-offset,slant,halfB,radiusB);
    crossingFlipped=Collision.capsuleCapsule(originB,centreA+{0.03,0.02,-L}-offset,slant,halfB,radiusB,originA,centreA,x,halfA,radiusA);
    endToSide=Collision.capsuleCapsule(originA,centreA,z,halfA,radiusA,originB,centreA+{0,-0.01,-(halfA+L)}-offset,{0,1,0},halfB,radiusB);
    endToEnd=Collision.capsuleCapsule(originA,centreA,x,halfA,radiusA,originB,centreA+{halfA+halfB+L,0,0}-offset,x,halfB,radiusB);
    along=Collision.capsuleCapsule(originA,centreA,x,halfA,radiusA,originB,centreA+{0.05,0,-L}-offset,x,halfB,radiusB);
    assert(abs(crossing.gap-(L-radiusA-radiusB))<1e-12,"Crossing capsules are apart by the distance of their axes less the radii");
    assert(abs(endToSide.gap-(L-radiusA-radiusB))<1e-12,"A capsule end over another capsule's side is apart by its height less the radii");
    assert(abs(endToEnd.gap-(L-radiusA-radiusB))<1e-12,"Capsules in one line are apart by the distance of their facing ends less the radii");
    assert(abs(along.gap-(L-radiusA-radiusB))<1e-12,"Capsules lying along each other are apart by the distance of their axes less the radii");
    assert(abs(crossingFlipped.gap-crossing.gap)<1e-12,"The gap does not depend on the order of the capsules");
    for i in 1:3 loop
      assert(abs(crossing.n[i]-z[i])<1e-12 and abs(endToSide.n[i]-z[i])<1e-12 and abs(along.n[i]-z[i])<1e-12,
        "The normal of a capsule over another runs up from b to a");
      assert(abs(endToEnd.n[i]+x[i])<1e-12,"The normal of capsules in one line runs along the line from b to a");
      // The nearest points themselves: on a at 0.015 m along x, its lower end, its end towards b, and its middle.
      assert(abs(crossing.armA[i]-(centreA[i]+0.015*x[i]-radiusA*z[i]))<1e-12,"crossing: witness point on a");
      assert(abs(endToSide.armA[i]-(centreA[i]-(halfA+radiusA)*z[i]))<1e-12,"end to side: witness point on a");
      assert(abs(endToEnd.armA[i]-(centreA[i]+(halfA+radiusA)*x[i]))<1e-12,"end to end: witness point on a");
      assert(abs(along.armA[i]-(centreA[i]-radiusA*z[i]))<1e-12,"along: witness point on a is under its middle");
      // The two witness points are apart by the gap along the normal.
      assert(abs(crossing.armA[i]-crossing.armB[i]-offset[i]-crossing.gap*crossing.n[i])<1e-12,"crossing: witness points");
      assert(abs(endToSide.armA[i]-endToSide.armB[i]-offset[i]-endToSide.gap*endToSide.n[i])<1e-12,"end to side: witness points");
      assert(abs(endToEnd.armA[i]-endToEnd.armB[i]-offset[i]-endToEnd.gap*endToEnd.n[i])<1e-12,"end to end: witness points");
      assert(abs(along.armA[i]-along.armB[i]-offset[i]-along.gap*along.n[i])<1e-12,"along: witness points");
      assert(abs(crossingFlipped.n[i]+crossing.n[i])<1e-12 and abs(crossingFlipped.armA[i]-crossing.armB[i])<1e-12
        and abs(crossingFlipped.armB[i]-crossing.armA[i])<1e-12,"The pair with its capsules exchanged is the flipped point");
    end for;
  end CapsulePairs;

  function offSurface "How far a contact point on a capsule b is from having a unit normal across the capsule's axis and its witness point on the capsule's surface there"
    input MultiBodyLie.Collision.ContactPoint point "A contact point whose shape b is the capsule";
    input Real onSegment[3](each unit="m") "The point of the capsule's segment the contact is at, as armB is given";
    input Real axis[3] "Unit vector along the capsule";
    input Real radius(unit="m") "Radius of the capsule";
    output Real error "Largest of: the normal's deviation from unit length, its component along the axis, and the distance of armB from onSegment + radius * n";
  protected
    Real w[3](each unit="m") "From the point on the segment to the witness point";
  algorithm
    w:=point.armB-onSegment;
    error:=max({abs(point.n*point.n-1),abs(point.n*axis),abs(w[1]-radius*point.n[1]),abs(w[2]-radius*point.n[2]),
      abs(w[3]-radius*point.n[3])});
  end offSurface;

  model CapsuleEdgeCases "Capsules at a very small angle keep their nearest points, and a centreline that is met gives a normal across the capsule with witness points on the surfaces"
    import Rumoca.MultiBodyLie.Collision;
    parameter Real origin[3](each unit="m")={1024,-2048,512} "Frame of both shapes, far from the world origin";
    parameter Real centre[3](each unit="m")={0.01,0.02,-0.01} "A point in that frame";
    parameter Real x[3]={1,0,0};
    parameter Real z[3]={0,0,1};
    parameter Real slant[3]={0.6,0.8,0} "A unit vector that is least along z";
    parameter Real tilted[3]={1,2,2}/3 "A unit vector that is least along x";
    parameter Real e=5e-7 "Sine of the small angle between two capsules";
    parameter Real d(unit="m")=1e-8 "Distance of their centrelines";
    // a along x and b at the angle asin(e) to it in the horizontal plane, b's middle placed so that the
    // nearest points are strictly inside both segments: at sqrt(1 - e^2) / 2 on a and at 1 / 2 on b, d apart
    // along z. Taken as parallel, the pair would be returned about 2.5e-7 m apart with a normal along y.
    Collision.ContactPoint nearlyParallel "Two capsules of half length 1 and radius 0.02 at that angle";
    // A sphere of radius 0.1 centred on the segment of a capsule of half length 1 and radius 0.2.
    Collision.ContactPoint onAxisZ "At the middle of a capsule along z";
    Collision.ContactPoint onAxisX "At the middle of a capsule along x";
    Collision.ContactPoint onAxisSlant "At the middle of a capsule along the slant";
    Collision.ContactPoint onAxisTilted "At the middle of a tilted capsule";
    Collision.ContactPoint atEnd "At the end of a capsule along z";
    // Two capsules of half length 1 and radii 0.02 and 0.03 whose centrelines meet at their middles.
    Collision.ContactPoint meeting "a along x through b along the slant";
    Collision.ContactPoint collinear "a and b both along z";
  equation
    nearlyParallel=Collision.capsuleCapsule(origin,zeros(3),x,1,0.02,origin,{0,-e/2,d},{sqrt(1-e^2),e,0},1,0.02);
    onAxisZ=Collision.sphereCapsule(origin,centre,0.1,origin,centre,z,1,0.2);
    onAxisX=Collision.sphereCapsule(origin,centre,0.1,origin,centre,x,1,0.2);
    onAxisSlant=Collision.sphereCapsule(origin,centre,0.1,origin,centre,slant,1,0.2);
    onAxisTilted=Collision.sphereCapsule(origin,centre,0.1,origin,centre,tilted,1,0.2);
    atEnd=Collision.sphereCapsule(origin,centre+z,0.1,origin,centre,z,1,0.2);
    meeting=Collision.capsuleCapsule(origin,centre,x,1,0.02,origin,centre,slant,1,0.03);
    collinear=Collision.capsuleCapsule(origin,centre,z,1,0.02,origin,centre,z,1,0.03);
    assert(abs(nearlyParallel.gap-(d-0.04))<1e-12,"Capsules at a very small angle are apart by the distance of their centrelines less the radii");
    assert(abs(nearlyParallel.n[1])<1e-6 and abs(nearlyParallel.n[2])<1e-6 and abs(nearlyParallel.n[3]+1)<1e-6,
      "Their normal runs between the nearest points of the centrelines, here down from b to a");
    assert(abs(nearlyParallel.armA[1]-sqrt(1-e^2)/2)<1e-9 and abs(nearlyParallel.armA[2])<1e-9 and abs(nearlyParallel.armA[3]-0.02)<1e-9,
      "Their witness point on a is over the nearest point of a's centreline");
    assert(abs(onAxisZ.gap+0.3)<1e-12 and abs(onAxisX.gap+0.3)<1e-12 and abs(onAxisSlant.gap+0.3)<1e-12
      and abs(onAxisTilted.gap+0.3)<1e-12 and abs(atEnd.gap+0.3)<1e-12,
      "A sphere centred on a capsule's segment overlaps by the sum of the radii");
    assert(Tests.CollisionTests.offSurface(onAxisZ,centre,z,0.2)<1e-12 and Tests.CollisionTests.offSurface(onAxisX,centre,x,0.2)<1e-12
      and Tests.CollisionTests.offSurface(onAxisSlant,centre,slant,0.2)<1e-12
      and Tests.CollisionTests.offSurface(onAxisTilted,centre,tilted,0.2)<1e-12
      and Tests.CollisionTests.offSurface(atEnd,centre+z,z,0.2)<1e-12,
      "A sphere centred on a capsule's segment gets a unit normal across the capsule and a witness point on the capsule's surface");
    assert(abs(meeting.gap+0.05)<1e-12 and abs(collinear.gap+0.05)<1e-12,"Capsules whose centrelines meet overlap by the sum of the radii");
    assert(Tests.CollisionTests.offSurface(meeting,centre,slant,0.03)<1e-12 and abs(meeting.n*x)<1e-12
      and Tests.CollisionTests.offSurface(collinear,centre,z,0.03)<1e-12,
      "Capsules whose centrelines meet get a unit normal across both and witness points on their surfaces");
    for i in 1:3 loop
      assert(abs(onAxisZ.armA[i]-(centre[i]-0.1*onAxisZ.n[i]))<1e-12 and abs(meeting.armA[i]-(centre[i]-0.02*meeting.n[i]))<1e-12
        and abs(collinear.armA[i]-(centre[i]-0.02*collinear.n[i]))<1e-12,
        "The witness point on a is opposite, at a's own radius");
    end for;
  end CapsuleEdgeCases;

  model BodiesAgainstPairs "The shape tables of two bodies give the sum of their pairs' wrenches: balanced, the same in either order, mixed materials, and only for groups that may touch"
    import Rumoca.MultiBodyLie.Collision;
    import Kind=Rumoca.MultiBodyLie.Collision.ShapeKind;
    parameter Real r0A[3](each unit="m")={1024,-2048,512} "Frame of body a, far from the world origin";
    parameter Real offset[3](each unit="m")={0.25,0.125,-0.1875} "From a's frame to b's; binary fractions";
    parameter Real TA[3,3]=MultiBodyLie.Frames.axesRotationsT({1,2,3},{0.2,-0.3,0.5}) "World-to-frame rotation of a";
    parameter Real TB[3,3]=MultiBodyLie.Frames.axesRotationsT({3,1,2},{-0.4,0.1,0.3}) "World-to-frame rotation of b";
    parameter Real QA[3,3]=MultiBodyLie.Frames.axesRotationsT({2,3,1},{0.3,0.2,-0.1}) "From a's frame to its capsule's frame";
    parameter Real QBox[3,3]=MultiBodyLie.Frames.axesRotationsT({1,3,2},{-0.2,0.4,0.1}) "From b's frame to its box's frame";
    parameter Real QB[3,3]=MultiBodyLie.Frames.axesRotationsT({2,1,3},{0.5,-0.1,0.2}) "From b's frame to its capsule's frame";
    parameter Real axisA[3]=transpose(TA)*QA[1,:] "a's capsule, world axes";
    parameter Real axisB[3]=transpose(TB)*QB[1,:] "b's capsule, world axes";
    parameter Real TBox[3,3]=QBox*TB "World-to-box rotation";
    parameter Real across[3]=cross(axisA,axisB)/sqrt(cross(axisA,axisB)*cross(axisA,axisB)) "Unit vector across both capsules";
    parameter Real besideA[3]=cross(axisA,across) "Unit vector across a's capsule";
    parameter Real besideB[3]=cross(axisB,across) "Unit vector across b's capsule";
    // Every pair that may touch overlaps by 5 mm by construction. Each point is given in world axes relative
    // to the frame of its own body.
    parameter Real sphereA[3](each unit="m")={0.01,0.02,-0.01} "a's first sphere, radius 0.03";
    parameter Real sphereB[3](each unit="m")=sphereA+0.045*{2,-1,2}/3-offset "b's sphere, radius 0.02: 0.045 from a's first sphere";
    parameter Real boxB[3](each unit="m")=sphereA-transpose(TBox)*{0.075,0.01,0.005}-offset
      "b's box, half extents {0.05, 0.03, 0.02}: a's first sphere is 0.025 over its +x face";
    parameter Real capsuleA[3](each unit="m")=sphereB+offset-0.01*axisA-0.03*besideA
      "a's capsule, radius 0.015, half length 0.04: b's sphere is 0.03 beside its segment";
    parameter Real capsuleB[3](each unit="m")=capsuleA+0.03*across-offset
      "b's capsule, radius 0.02, half length 0.05: its segment crosses a's at 0.03";
    parameter Real sphereA2[3](each unit="m")=capsuleB+offset+0.02*axisB+0.03*besideB
      "a's second sphere, radius 0.015: 0.03 beside the segment of b's capsule";
    parameter Kind kindA[3]={Kind.Sphere,Kind.Capsule,Kind.Sphere};
    parameter Real rA[3,3](each unit="m")={TA*sphereA,TA*capsuleA,TA*sphereA2} "Shape origins in a's frame";
    parameter Real shapeTA[3,3,3]={identity(3),QA,identity(3)};
    parameter Real sizeA[3,3](each unit="m")={{0.03,0,0},{0.015,0.04,0},{0.015,0,0}};
    parameter Kind kindB[3]={Kind.Sphere,Kind.Box,Kind.Capsule};
    parameter Real rB[3,3](each unit="m")={TB*sphereB,TB*boxB,TB*capsuleB} "Shape origins in b's frame";
    parameter Real shapeTB[3,3,3]={identity(3),QBox,QB};
    parameter Real sizeB[3,3](each unit="m")={{0.02,0,0},{0.05,0.03,0.02},{0.02,0.05,0}};
    // Every shape has its own group. Five pairs may touch; a's capsule against the box (a pair without
    // geometry), a's first sphere against b's capsule and a's second sphere against b's sphere and box may not.
    parameter Boolean collides[6,6]={
      {false,false,false,true,true,false},
      {false,false,false,true,false,true},
      {false,false,false,false,false,true},
      {true,true,false,false,false,false},
      {true,false,false,false,false,false},
      {false,true,true,false,false,false}};
    parameter Real k[2](each unit="N/m")={1e4,3e4} "a's shapes are of material 1, b's of material 2";
    parameter Real d[2](each unit="s/m")={0.5,0.3};
    parameter Real mu[2]={0.8,0.5};
    parameter Real eps[2](each unit="m")={1e-4,2e-4};
    parameter Real v_eps[2](each unit="m/s")={0.01,0.02};
    parameter Collision.Material mixed(k=2e4,d=0.4,mu=0.8,eps=1.5e-4,v_eps=0.015) "Means of the two materials; the larger friction";
    parameter Real v0A[3](each unit="m/s")={0.03,-0.04,-0.05};
    parameter Real wA[3](each unit="rad/s")={0.7,-1.1,0.4} "Resolved in a's frame";
    parameter Real v0B[3](each unit="m/s")={-0.02,0.01,0.06};
    parameter Real wB[3](each unit="rad/s")={-0.3,0.9,0.2} "Resolved in b's frame";
    // The five pairs from the geometry functions, in the order of the tables.
    Collision.ContactPoint point1 "a's first sphere against b's sphere";
    Collision.ContactPoint point2 "a's first sphere against b's box";
    Collision.ContactPoint point3 "a's capsule against b's sphere";
    Collision.ContactPoint point4 "a's capsule against b's capsule";
    Collision.ContactPoint point5 "a's second sphere against b's capsule";
    parameter Collision.Material same=Collision.pairMaterial(mixed,mixed) "A material paired with itself";
    parameter Collision.Material extreme(k=1e308,d=1e-310,mu=0.8,eps=1e-4,v_eps=0.01)
      "A stiffness whose double is not a number of the machine, and a damping below the smallest normal number";
    parameter Collision.Material extremeSame=Collision.pairMaterial(extreme,extreme) "That material paired with itself";
    Real f1[3](each unit="N"),f2[3](each unit="N"),f3[3](each unit="N"),f4[3](each unit="N"),f5[3](each unit="N")
      "Force of each pair on a";
    Real t1[3](each unit="N.m"),t2[3](each unit="N.m"),t3[3](each unit="N.m"),t4[3](each unit="N.m"),t5[3](each unit="N.m")
      "Its torque on a";
    Real g1[3](each unit="N"),g2[3](each unit="N"),g3[3](each unit="N"),g4[3](each unit="N"),g5[3](each unit="N")
      "Force of each pair on b";
    Real s1[3](each unit="N.m"),s2[3](each unit="N.m"),s3[3](each unit="N.m"),s4[3](each unit="N.m"),s5[3](each unit="N.m")
      "Its torque on b";
    Real f[3](each unit="N") "Sum of the pairs' forces on a";
    Real t[3](each unit="N.m") "Sum of their torques on a";
    Real g[3](each unit="N") "Sum of their forces on b";
    Real s[3](each unit="N.m") "Sum of their torques on b";
    Real wAWorld[3](each unit="rad/s") "Angular velocity of a, world axes";
    Real wBWorld[3](each unit="rad/s") "Angular velocity of b, world axes";
    Real fA[3](each unit="N");
    Real tauA[3](each unit="N.m");
    Real fB[3](each unit="N");
    Real tauB[3](each unit="N.m");
    Real fAx[3](each unit="N") "Force on a with the two bodies exchanged";
    Real tauAx[3](each unit="N.m");
    Real fBx[3](each unit="N");
    Real tauBx[3](each unit="N.m");
    Real moment[3](each unit="N.m") "Total moment of the two wrenches about the origin of a's frame";
    Real scale(unit="N") "Size of the forces compared";
  equation
    moment=tauA+tauB+cross(offset,fB);
    wAWorld=transpose(TA)*wA;
    wBWorld=transpose(TB)*wB;
    point1=Collision.sphereSphere(r0A,sphereA,0.03,r0A+offset,sphereB,0.02);
    point2=Collision.sphereBox(r0A,sphereA,0.03,r0A+offset,boxB,TBox,{0.05,0.03,0.02});
    point3=Collision.flipped(Collision.sphereCapsule(r0A+offset,sphereB,0.02,r0A,capsuleA,axisA,0.04,0.015));
    point4=Collision.capsuleCapsule(r0A,capsuleA,axisA,0.04,0.015,r0A+offset,capsuleB,axisB,0.05,0.02);
    point5=Collision.sphereCapsule(r0A,sphereA2,0.015,r0A+offset,capsuleB,axisB,0.05,0.02);
    (f1,t1,g1,s1)=Collision.pairWrenches(point1,v0A,wAWorld,v0B,wBWorld,mixed);
    (f2,t2,g2,s2)=Collision.pairWrenches(point2,v0A,wAWorld,v0B,wBWorld,mixed);
    (f3,t3,g3,s3)=Collision.pairWrenches(point3,v0A,wAWorld,v0B,wBWorld,mixed);
    (f4,t4,g4,s4)=Collision.pairWrenches(point4,v0A,wAWorld,v0B,wBWorld,mixed);
    (f5,t5,g5,s5)=Collision.pairWrenches(point5,v0A,wAWorld,v0B,wBWorld,mixed);
    f=f1+f2+f3+f4+f5;
    t=t1+t2+t3+t4+t5;
    g=g1+g2+g3+g4+g5;
    s=s1+s2+s3+s4+s5;
    assert(abs(point1.gap+0.005)<1e-12 and abs(point2.gap+0.005)<1e-12 and abs(point3.gap+0.005)<1e-12
      and abs(point4.gap+0.005)<1e-12 and abs(point5.gap+0.005)<1e-12,"Every pair of the fixture overlaps by 5 mm");
    assert(f1*point1.n>1 and f2*point2.n>1 and f3*point3.n>1 and f4*point4.n>1 and f5*point5.n>1,
      "Every pair of the fixture presses");
    (fA,tauA,fB,tauB)=Collision.bodiesWrench(r0A,TA,wA,v0A,kindA,rA,shapeTA,sizeA,ones(3),{1,2,3},
      r0A+offset,TB,wB,v0B,kindB,rB,shapeTB,sizeB,fill(2,3),{4,5,6},k,d,mu,eps,v_eps,collides);
    (fBx,tauBx,fAx,tauAx)=Collision.bodiesWrench(r0A+offset,TB,wB,v0B,kindB,rB,shapeTB,sizeB,fill(2,3),{4,5,6},
      r0A,TA,wA,v0A,kindA,rA,shapeTA,sizeA,ones(3),{1,2,3},k,d,mu,eps,v_eps,collides);
    assert(abs(same.k-mixed.k)<=0 and abs(same.d-mixed.d)<=0 and abs(same.mu-mixed.mu)<=0 and abs(same.eps-mixed.eps)<=0
      and abs(same.v_eps-mixed.v_eps)<=0,"Two shapes of one material have exactly that material");
    assert(abs(extremeSame.k-extreme.k)<=0 and abs(extremeSame.d-extreme.d)<=0 and abs(extremeSame.eps-extreme.eps)<=0
      and abs(extremeSame.v_eps-extreme.v_eps)<=0,"Two shapes of one material have exactly that material at the ends of the number range too");
    assert(abs(Collision.midpoint(1e308,-1e308))<=0 and abs(Collision.midpoint(3e307,1e308)-6.5e307)<1e293
      and abs(Collision.midpoint(1e308,3e307)-Collision.midpoint(3e307,1e308))<=0 and abs(Collision.midpoint(-2,-4)+3)<=0
      and abs(Collision.midpoint(-1,3)-1)<=0,
      "The mean of two numbers is finite for large numbers of either sign and the same in either order");
    scale=sqrt(f1*f1+f2*f2+f3*f3+f4*f4+f5*f5);
    for i in 1:3 loop
      assert(abs(fA[i]-f[i])<1e-9*scale and abs(tauA[i]-t[i])<1e-9*scale
        and abs(fB[i]-g[i])<1e-9*scale and abs(tauB[i]-s[i])<1e-9*scale,
        "The wrenches of two bodies are the sums of the wrenches of the pairs of shapes that may touch");
      assert(abs(fA[i]+fB[i])<=0,"The forces on the two bodies are exactly opposite");
      assert(abs(moment[i])<1e-9*scale,
        "The wrenches on the two bodies have no total moment");
      assert(abs(fAx[i]-fA[i])<1e-9*scale and abs(tauAx[i]-tauA[i])<1e-9*scale and abs(fBx[i]-fB[i])<1e-9*scale
        and abs(tauBx[i]-tauB[i])<1e-9*scale,"Exchanging the two bodies exchanges their wrenches");
    end for;
  end BodiesAgainstPairs;

  model CollidingBodies "Two free bodies with a BodyPair meet off centre: their momentum and angular momentum stay, and they part"
    import Rumoca.MultiBodyLie.Collision;
    parameter Real mA(unit="kg")=0.2;
    parameter Real mB(unit="kg")=0.3;
    parameter Real IA[3](each unit="kg.m2")={1e-4,2e-4,1.5e-4} "Principal inertias of a about its origin";
    parameter Real IB[3](each unit="kg.m2")={2e-4,1e-4,3e-4} "Principal inertias of b about its origin";
    parameter Real vA0[3](each unit="m/s")={0.5,0,0} "a moves towards b at the start";
    parameter Real wB0[3](each unit="rad/s")={0.3,-0.2,0.1} "b spins at the start";
    inner MultiBodyLie.World world(g=0,enableAnimation=false);
    inner Simulation.Robotics.Scene scene(k={1e4});
    MultiBodyLie.Parts.Body a(m=mA,I_11=IA[1],I_22=IA[2],I_33=IA[3],
      r_0(start={0,0,0},each fixed=true),v_0(start=vA0,each fixed=true),
      angles_fixed=true,w_0_fixed=true,w_0_start={0,0,0});
    MultiBodyLie.Parts.Body b(m=mB,I_11=IB[1],I_22=IB[2],I_33=IB[3],
      r_0(start={0.1,0.02,0.01},each fixed=true),v_0(start={0,0,0},each fixed=true),
      angles_fixed=true,w_0_fixed=true,w_0_start=wB0);
    Simulation.Robotics.BodyPair pair(nA=1,sizeA={{0.03,0,0}},nB=1,sizeB={{0.02,0,0}}) "A sphere of 30 mm against a sphere of 20 mm";
    Real p[3](each unit="kg.m/s") "Total momentum";
    Real L[3](each unit="kg.m2/s") "Total angular momentum about the world origin";
  equation
    connect(a.frame_a,pair.frame_a);
    connect(b.frame_a,pair.frame_b);
    pair.v0A=a.v_0;
    pair.v0B=b.v_0;
    p=mA*a.v_0+mB*b.v_0;
    L=mA*cross(a.r_0,a.v_0)+transpose(a.frame_a.R.T)*(IA.*a.frame_a.R.w)
      +mB*cross(b.r_0,b.v_0)+transpose(b.frame_a.R.T)*(IB.*b.frame_a.R.w);
    // a reaches b after about 0.11 s; the contact lasts about 0.01 s.
    assert(time<0.19 or (b.v_0[1]>0.1 and (b.r_0-a.r_0)*(b.v_0-a.v_0)>0),"The bodies must have met and be parting at the end of the run");
    for i in 1:3 loop
      assert(abs(p[i]-mA*vA0[i])<1e-8,"Contact between two bodies must not change their total momentum");
      assert(abs(L[i]-IB[i]*wB0[i])<1e-6,"Contact between two bodies must not change their total angular momentum");
    end for;
  end CollidingBodies;

  model SceneTables "A scene's default tables are the ground plane, one material and one group"
    import Rumoca.MultiBodyLie.Collision;
    Simulation.Robotics.Scene scene;
  equation
    assert(scene.nStatic==1 and scene.staticKind[1]==Collision.ShapeKind.Plane,
      "The default scene is the ground plane");
    assert(Collision.maxPoints[Collision.ShapeKind.Plane,Collision.ShapeKind.Sphere]==1
      and Collision.maxPoints[Collision.ShapeKind.Plane,Collision.ShapeKind.Box]==8
      and Collision.maxPoints[Collision.ShapeKind.Box,Collision.ShapeKind.Box]==4,
      "The pair table gives one point for plane-sphere, eight for plane-box and up to four for box-box");
  end SceneTables;

  model StandaloneGeometry "A standalone shape query feeds the multibody force API"
    import Geometry = Rumoca.Collision;
    import MultibodyCollision = Rumoca.MultiBodyLie.Collision;
    function legacyBox = MultiBodyLie.Collision.boxBoxSupport;
    parameter MultibodyCollision.ShapeKind sphere=MultibodyCollision.ShapeKind.Sphere;
    Geometry.ContactPoint point "Contact between two spheres in world axes";
    Real force[3](each unit="N") "Force on the first sphere";
    Real boxWitness[7] "Gap, normal, and witness from a legacy function alias";
  equation
    point=Geometry.shapePair(sphere,{0.75+time,0,0},zeros(3),identity(3),{0.5,0,0},
      Geometry.ShapeKind.Sphere,zeros(3),zeros(3),identity(3),{0.5,0,0});
    force=MultibodyCollision.contactForce(point,{1,0,0},MultibodyCollision.Material());
    boxWitness=legacyBox({0.9+time,0,0},fill(0.5,3),identity(3),zeros(3),fill(0.5,3),identity(3));
    assert(abs(point.gap-(time-0.25))<1e-12,"The standalone query gives the signed sphere gap");
    assert(abs(boxWitness[1]-(time-0.1))<1e-12,"A downstream Modelica function alias resolves the existing box query");
    assert(force[1]>=0 and (time>=0.25 or force[1]>0) and abs(force[2])+abs(force[3])<1e-12,
      "The shared witness drives a compressive force in the existing multibody API");
  end StandaloneGeometry;

  model BoundsAndMesh "Bounding volumes and mesh witnesses against unit geometry"
    import Geometry = Rumoca.Collision;
    parameter Real vertices[8,3]=[-1,-1,-1;1,-1,-1;-1,1,-1;1,1,-1;-1,-1,1;1,-1,1;-1,1,1;1,1,1];
    parameter Integer triangles[12,3]=[1,3,2;2,3,4;5,6,7;6,8,7;1,2,5;2,6,5;3,7,4;4,7,8;1,5,3;3,5,7;2,4,6;4,8,6];
    parameter Real planes[6,4]=[1,0,0,1;-1,0,0,1;0,1,0,1;0,-1,0,1;0,0,1,1;0,0,-1,1];
    Real shifted[8,3],overlap[4],outside[4];
    Geometry.ContactPoint affine,rejected,clipped,miss;
  equation
    shifted={{vertices[i,j]+(if j==1 then 1.5 else 0) for j in 1:3} for i in 1:8};
    overlap=Geometry.hexahedronGap(shifted,vertices,triangles);
    outside=Geometry.triangleMeshGap({2,0.2,0.3},vertices,triangles);
    affine=Geometry.pointConvexPlanes({1.8,0,0},diagonal({0.5,1,1}),planes);
    rejected=Geometry.pointConvexPlanes({1.2,1.5,0},identity(3),planes);
    clipped=Geometry.triangleConvex([0.8,0,0;1.2,0.1,0;0.8,0,0.1],planes,zeros(3));
    miss=Geometry.triangleConvex([1.2,0,0;1.3,0.1,0;1.2,0,0.1],planes,zeros(3));
    assert(Geometry.sphereBoundsOverlap({0,0,0},1,{2,0,0},1)
      and not Geometry.sphereBoundsOverlap({0,0,0},1,{2.01,0,0},1),"Bounding spheres include touching candidates");
    assert(Geometry.sphereBoundsOverlap({0,0,0},1,{1.99,0,0},1,includeTouching=false)
      and not Geometry.sphereBoundsOverlap({0,0,0},1,{2,0,0},1,includeTouching=false),
      "A strict bounding-sphere scan excludes touching candidates");
    assert(Geometry.aabbOverlap(fill(-1,3),fill(1,3),{1,-1,-1},{2,1,1})
      and not Geometry.aabbOverlap(fill(-1,3),fill(1,3),{1.01,-1,-1},{2,1,1}),"Box bounds include touching candidates");
    assert(abs(Geometry.boundsProjectionMin(fill(-1,3),fill(1,3),{-2,3,0})+5)<1e-12,
      "Box projection includes mixed axis signs");
    assert(abs(overlap[1]+0.5)<1e-12 and overlap[2]>0.99,"Hexahedra separate along their supporting axis");
    assert(abs(outside[1]-1)<1e-12 and outside[2]>0.99,"Nearest mesh face gives the exterior gap and normal");
    assert(Geometry.insideTriangleMesh({0,0,0},vertices,triangles)
      and not Geometry.insideTriangleMesh({2,0,0},vertices,triangles),"Mesh parity distinguishes interior from exterior");
    assert(abs(affine.gap+0.2)<1e-12 and abs(affine.armB[1]-2)<1e-12,"Affine hull gap and witness use world units");
    assert(abs(rejected.gap-0.2)<1e-12 and max(abs(rejected.n-{1,0,0}))<1e-12
      and max(abs(rejected.armB-{1,1.5,0}))<1e-12,"An early rejection retains the first separating plane's witness");
    assert(clipped.gap<0 and abs(miss.gap)<1e-12,"Clipping admits the crossing triangle and rejects the separated one");
  end BoundsAndMesh;

  model ConvexPairOrder "Rejected candidate pairs leave the contact prefix intact"
    import Pairs = Rumoca.Collision.ConvexPairs;
    parameter Pairs.Colliders colliders(shapes=4,maxVertices=2,pairs=4,
      body={1,2,3,4},pair={{1,2},{1,3},{2,3},{1,4}},center=zeros(4,3),
      bound=fill(0.5,4),sweep=fill(0.5,4),vertices=zeros(4,2,3));
    parameter Pairs.Colliders packed(shapes=4,maxVertices=2,pairs=4,packedVertexCount=4,
      body=colliders.body,pair=colliders.pair,center=colliders.center,bound=colliders.bound,
      sweep=colliders.sweep,vertices=zeros(1,2,3),packedVertices=zeros(5,3),
      vertexStart={1,2,3,4,5});
    parameter Real position[4,3]={{0,0,0},{3,0,0},{0.75,0,0},{-0.25,0,0}};
    parameter Real rotation[4,3,3]={identity(3) for body in 1:4};
    Real point[3,3], normal[3,3], gap[3];
    Integer body[3], other[3], count;
    Real packedPoint[3,3], packedNormal[3,3], packedGap[3];
    Integer packedBody[3], packedOther[3], packedCount;
  equation
    (point,normal,gap,body,other,count)=Pairs.appendSelfContacts(colliders,position,rotation,1,
      zeros(3,3),{{0,0,1},{0,0,0},{0,0,0}},{0.1,0,0},{2,0,0},{0,0,0});
    (packedPoint,packedNormal,packedGap,packedBody,packedOther,packedCount)=
      Pairs.appendSelfContacts(packed,position,rotation,1,
        zeros(3,3),{{0,0,1},{0,0,0},{0,0,0}},{0.1,0,0},{2,0,0},{0,0,0});
    assert(count==3 and body[1]==2 and body[2]==1 and body[3]==1
      and other[1]==0 and other[2]==3 and other[3]==4,
      "The scan skips separated pairs and retains the order after terrain contacts");
    assert(abs(gap[1]-0.1)<1e-12 and abs(gap[2]+0.25)<1e-12 and abs(gap[3]+0.75)<1e-12,
      "The terrain gap and each pair's signed gap are preserved");
    assert(packedCount==count and max(abs(packedBody-body))==0 and max(abs(packedOther-other))==0
      and max(abs(packedGap-gap))<1e-12 and max(abs(packedPoint-point))<1e-12
      and max(abs(packedNormal-normal))<1e-12,
      "The packed one-vertex sphere uses the same endpoints as the padded hull");
  end ConvexPairOrder;

  model SurfaceWitnesses "Closest points on segments and two-sided triangles"
    import Geometry = Rumoca.Collision;
    constant Real face[3,3]=[0,0,0;2,0,0;0,2,0];
    constant Real collapsed[3,3]=[0,0,0;1,0,0;2,0,0];
    Real crossing[2,3],parallel[2,3],collapsedContact[2,3];
    Real raised[3,3],separated[2,3],coplanar[2,3],opposite[2,3];
  equation
    crossing=Geometry.closestSegmentTriangle({.5,.5,-1-time},{.5,.5,1},face);
    parallel=Geometry.closestSegmentTriangle({-1,.5,1+time},{3,.5,1+time},face);
    collapsedContact=Geometry.closestSegmentTriangle({1,1,0},{1,1,0},collapsed);
    raised=[.25,.25,.5+time;.75,.25,.5+time;.25,.75,.5+time];
    separated=Geometry.closestTriangleTriangle(face,raised);
    opposite=Geometry.closestTriangleTriangle(raised,face);
    coplanar=Geometry.closestTriangleTriangle(face,[.25,.25,0;1,.25,0;.25,1,0]);
    assert(max(abs(crossing[1,:]-{.5,.5,0}))<1e-12 and max(abs(crossing[1,:]-crossing[2,:]))<1e-12,
      "A segment crossing a triangle has a common witness");
    assert(max(abs(parallel[1,:]-parallel[2,:]-{0,0,1+time}))<1e-12,
      "A segment over the face attains the plane distance even when both endpoints project outside");
    assert(max(abs(collapsedContact[2,:]-{1,0,0}))<1e-12,"A collapsed triangle retains its edge witnesses");
    assert(max(abs(separated[2,:]-separated[1,:]-{0,0,.5+time}))<1e-12
      and max(abs(opposite[1,:]-opposite[2,:]-{0,0,.5+time}))<1e-12,
      "Parallel triangles return the nearest witnesses in input order");
    assert(max(abs(coplanar[1,:]-coplanar[2,:]))<1e-12,"Overlapping coplanar triangles share a witness");
  end SurfaceWitnesses;

  model SweptSpheres "Exact first hit for fixed-radius spheres over a finite sweep"
    Boolean crossing, tangent, miss, overlap, apart, offsetHit;
    Real crossTime, missTime, overlapTime, apartTime, offsetTime;
    discrete Real tangentTime;
  equation
    (crossing,crossTime)=Collision.sweptSphereSphere({4,0,0},zeros(3),.5,{-4,0,0},
      zeros(3),zeros(3),.5,zeros(3),1);
    // The query horizon grows with time, and the hit flag is discrete-valued,
    // so this query runs at initialization and at sample events
    // (MLS 3.7 §3.8.5).
    when {initial(), sample(0.05, 0.05)} then
      (tangent,tangentTime)=Collision.sweptSphereSphere({4,1,0},zeros(3),.5,{-4,0,0},
        zeros(3),zeros(3),.5,zeros(3),1+time);
    end when;
    (miss,missTime)=Collision.sweptSphereSphere({4,1.000001,0},zeros(3),.5,{-4,0,0},
      zeros(3),zeros(3),.5,zeros(3),2);
    (overlap,overlapTime)=Collision.sweptSphereSphere({.75,0,0},zeros(3),.5,{2,0,0},
      zeros(3),zeros(3),.5,zeros(3),2);
    (apart,apartTime)=Collision.sweptSphereSphere({4,0,0},zeros(3),.5,{2,0,0},
      zeros(3),zeros(3),.5,zeros(3),2);
    (offsetHit,offsetTime)=Collision.sweptSphereSphere({1e16,1e16,0},{1.00000001,0,0},.5,{-2,0,0},
      {1e16,1e16,0},zeros(3),.5,zeros(3),2);
    assert(crossing and abs(crossTime-.75)<1e-12,"Sweep catches passage between clear endpoint poses");
    assert(tangent and abs(tangentTime-1)<1e-12,"Tangency is a hit including at the end of the query");
    assert(not miss and missTime==2 and not apart and apartTime==2,"Clear or separating trajectories miss");
    assert(overlap and overlapTime==0,"An initial overlap hits at zero");
    assert(offsetHit and abs(offsetTime-5e-9)<1e-15,"Separate origins preserve a small initial clearance");
  end SweptSpheres;

  model CapsuleBoxWitnesses
    parameter Real R[3,3]=[0,1,0;-1,0,0;0,0,1];
    Collision.ContactPoint separated, contained, swapped, degenerate;
    Real centerline[3];
  equation
    centerline=Collision.closestSegmentBoxCenterline({-.7,.8,0},{.9,.4,0},{1,1,1});
    separated=Collision.capsuleBox({0,0,0},{.3,0,1.5+time},{0,1,0},2,.2,
      zeros(3),zeros(3),R,{.4,.7,1});
    contained=Collision.shapePair(Collision.ShapeKind.Capsule,zeros(3),zeros(3),identity(3),{.2,2,0},
      Collision.ShapeKind.Box,zeros(3),zeros(3),identity(3),{1,2,2});
    swapped=Collision.shapePair(Collision.ShapeKind.Box,zeros(3),zeros(3),identity(3),{1,2,2},
      Collision.ShapeKind.Capsule,zeros(3),zeros(3),identity(3),{.2,2,0});
    degenerate=Collision.capsuleBox(zeros(3),{2,0,0},{1,0,0},0,.2,zeros(3),zeros(3),identity(3),{1,1,1});
    assert(max(abs(centerline-{.5,.5,0}))<1e-12,
      "A crossing of two face clearances can be the minimum inside a box");
    assert(abs(separated.gap-(.3+time))<1e-12 and abs(separated.n[3]-1)<1e-12,
      "A rotated box face is found with both endpoints outside its footprint");
    assert(abs(contained.gap+1.2)<1e-12 and contained.gap==swapped.gap and
      max(abs(contained.n+swapped.n))<1e-12,"Containment witness and argument exchange");
    assert(abs(degenerate.gap-.8)<1e-12,"Capsule with zero half length reduces to a sphere");
  end CapsuleBoxWitnesses;

  model ConvexMeshAssembly "An axially symmetric compound shape approaching a scaled mesh face"
    constant Real cube[6,4]=[1,0,0,1; -1,0,0,1; 0,1,0,1; 0,-1,0,1; 0,0,1,1; 0,0,-1,1];
    constant Real scale[3,3]=diagonal({.5,1,2});
    constant Real parts[3,7]=[-.22,0,0,.12,.12,.12,-1; 0,0,0,.19,.1,.1,1; .01,0,0,.08,.08,.08,0];
    constant Real meshes[2,13]=[0,0,0,3,.5,0,0,0,1,0,0,0,2;
      200,20,0,3,.5,0,0,0,1,0,0,0,2];
    constant Collision.Material material(k=7200,d=1.6,mu=.24,eps=.0003,v_eps=.1);
    Collision.ContactPoint hit, clear, turned;
    Real force[3], moment[3], expectedForce[3];
  equation
    hit=Collision.convexMeshAssemblyContact({2.30-time,0,0},identity(3),parts,zeros(3),scale,cube,.003);
    clear=Collision.convexMeshAssemblyContact({2.35+time,0,0},identity(3),parts,zeros(3),scale,cube,.003);
    turned=Collision.convexMeshAssemblyContact({2.30+time,0,0},diagonal({-1,-1,1}),parts,zeros(3),scale,cube,.003);
    assert(abs(hit.gap+.04+time)<1e-12 and max(abs(hit.n-{1,0,0}))<1e-12,
      "The mesh's nonuniform scale preserves world gaps and normals");
    assert(abs(hit.armA[1]+.34)<1e-12 and abs(hit.armB[1]-2)<1e-12,
      "The two witnesses lie on the sphere and the mesh");
    assert(clear.gap>=.003 and turned.gap>=.003,"Separated and turned bodies clear the mesh");
    (force,moment)=Collision.convexMeshSceneWrench({2.30-time,0,0},identity(3),{-1,0,0},zeros(3),
      parts,.35,meshes,cube,material,.003,.5);
    expectedForce=Collision.contactForce(hit,{-1,0,0},material);
    assert(force[1]>0 and max(abs(force-expectedForce))<1e-10 and max(abs(moment))<1e-12,
      "An approaching body receives the mesh wrench once");
  end ConvexMeshAssembly;

  model SupportPointBlend "The mean support point is a face, edge or vertex centroid on an exact tie, and continuous as the direction turns"
    constant Real cube[8,3]={{-.5,-.5,-.5},{.5,-.5,-.5},{-.5,.5,-.5},{.5,.5,-.5},{-.5,-.5,.5},{.5,-.5,.5},{-.5,.5,.5},{.5,.5,.5}};
    constant Real width=1e-3;
    Real face[3],edge[3],corner[3],half[3],turning[3],beyond[3],theta,w;
  equation
    face=Collision.meanSupportPoint(cube,{0,0,1});
    edge=Collision.meanSupportPoint(cube,{1,0,1}/sqrt(2));
    corner=Collision.meanSupportPoint(cube,{1,1,1}/sqrt(3));
    // Tilted so that the far top edge lies width/2 below the support plane: weight (1/2)^2 there.
    half=Collision.meanSupportPoint(cube,{.5*width,0,sqrt(1-(.5*width)^2)},width);
    // A slow tilt through the old 1e-6 m tie tolerance: the far top edge leaves the face gradually.
    theta=1e-5*time;
    w=max(0,1-sin(theta)/width)^2;
    turning=Collision.meanSupportPoint(cube,{sin(theta),0,cos(theta)},width);
    beyond=Collision.meanSupportPoint(cube,{sin(2*width),0,cos(2*width)},width);
    assert(max(abs(face-{0,0,.5}))<1e-12 and max(abs(edge-{.5,0,.5}))<1e-12 and max(abs(corner-{.5,.5,.5}))<1e-12,
      "An exact tie gives the face, edge or vertex centroid");
    assert(max(abs(half-{.5*(1-.25)/(1+.25),0,.5}))<1e-12,"A vertex halfway through the width has a quarter of the weight");
    assert(max(abs(turning-{.5*(1-w)/(1+w),0,.5}))<1e-12,
      "The support point moves continuously as the direction turns through a near tie");
    assert(max(abs(beyond-{.5,0,.5}))<1e-12,"A vertex deeper than the width has no weight");
    // The RDD2 propeller envelope resting flat on a launch fitting: an exact tie keeps the face centroid.
    assert(max(abs(Collision.meanSupportPoint({{-.125,-.125,-.009},{.125,-.125,-.009},{-.125,.125,-.009},{.125,.125,-.009},
      {-.125,-.125,.009},{.125,-.125,.009},{-.125,.125,.009},{.125,.125,.009}},{0,0,-1})-{0,0,-.009}))<1e-12,
      "A flat propeller envelope's face keeps its centroid");
  end SupportPointBlend;

  model CylinderBoxWitnesses "A cylinder against a box: analytic gaps and normals for a cap, a rim, a side and a curved edge contact, a capped search, and a continuous witness through a flat cap"
    constant Real r=.5,h=.1,width=1e-3,phi=.3;
    function checkCylinderBox
      input Real tilt "Cylinder tilt about y through a flat cap, inside the blending width";
      output Boolean passed;
    protected
      constant Real I[3,3]=identity(3);
      Collision.ContactPoint cap,capClear,rim,side,edge,edgeClear,capped,sweep;
      Boolean capOk,capClearOk,rimOk,sideOk,edgeOk,edgeClearOk,cappedOk,sweepOk;
    algorithm
      (cap,capOk):=Collision.cylinderBox(zeros(3),{0,0,1.05},{0,0,1},h,r,zeros(3),zeros(3),I,{1,1,1});
      (capClear,capClearOk):=Collision.cylinderBox({0,0,.3},{0,0,1},{0,0,1},h,r,zeros(3),zeros(3),I,{1,1,1});
      (rim,rimOk):=Collision.cylinderBox(zeros(3),{0,0,1.2},{sin(phi),0,cos(phi)},h,r,zeros(3),zeros(3),I,{1,1,1});
      (side,sideOk):=Collision.cylinderBox(zeros(3),{0,0,1.45},{1,0,0},h,r,zeros(3),zeros(3),I,{1,1,1});
      (edge,edgeOk):=Collision.cylinderBox(zeros(3),{1.3,0,1.3},{0,1,0},h,r,zeros(3),zeros(3),I,{1,1,1});
      (edgeClear,edgeClearOk):=Collision.cylinderBox(zeros(3),{1.4,0,1.4},{0,1,0},h,r,zeros(3),zeros(3),I,{1,1,1});
      (capped,cappedOk):=Collision.cylinderBox(zeros(3),{1.3,0,1.3},{0,1,0},h,r,zeros(3),zeros(3),I,{1,1,1},maxIterations=3);
      // Through a flat cap, inside the blending width: the witness slides from one rim side to the other through the centre.
      (sweep,sweepOk):=Collision.cylinderBox(zeros(3),{0,0,1.05},{sin(tilt),0,cos(tilt)},h,r,zeros(3),zeros(3),I,{1,1,1});
      assert(capOk and abs(cap.gap+.05)<1e-9 and max(abs(cap.n-{0,0,1}))<1e-9 and
        max(abs(cap.armA-{0,0,.95}))<1e-9 and max(abs(cap.armB-{0,0,1}))<1e-9,
        "A cap pressed flat into a face gives its depth and the cap's centre");
      assert(capClearOk and abs(capClear.gap-.2)<1e-9 and max(abs(capClear.armA-{0,0,.9}))<1e-9,
        "A separated cap gives its clearance, with the witness relative to its own frame");
      assert(rimOk and abs(rim.gap-(.2-h*cos(phi)-r*sin(phi)))<1e-9 and max(abs(rim.n-{0,0,1}))<1e-9 and
        max(abs(rim.armA-({0,0,1.2}-h*{sin(phi),0,cos(phi)}+r*{cos(phi),0,-sin(phi)})))<1e-9,
        "A tilted cylinder touches with its lowest rim point");
      assert(sideOk and abs(side.gap+.05)<1e-9 and max(abs(side.armA-{0,0,.95}))<1e-9,
        "A side lying along a face gives its depth at the middle of the side");
      // On a curved rim the depth converges to the tolerance, the normal only to about sqrt(tolerance/r).
      assert(edgeOk and abs(edge.gap-(.3*sqrt(2)-r))<1e-9 and max(abs(edge.n-{1,0,1}/sqrt(2)))<1e-4,
        "A rim across a box edge gives the curved penetration depth");
      assert(edgeClearOk and abs(edgeClear.gap-(.4*sqrt(2)-r))<1e-9 and max(abs(edgeClear.n-{1,0,1}/sqrt(2)))<1e-6,
        "A rim clear of a box edge gives the curved clearance");
      assert(not cappedOk,"A search stopped at its iteration cap is reported, not a quiet depth");
      assert(sweepOk and abs(sweep.gap-(.05-h*cos(tilt)-r*abs(sin(tilt))))<1e-9 and
        // Inside the blend the witness follows the normal with gain r^2/width (250 here), so EPA's normal error of
        // about 1e-8 moves it by micrometres.
        max(abs(sweep.armA-({0,0,1.05}-h*{sin(tilt),0,cos(tilt)}+r^2/width*sin(tilt)*{cos(tilt),0,-sin(tilt)})))<1e-5,
        "Through a flat cap the witness moves continuously across the cap's centre");
      passed:=true;
    end checkCylinderBox;
    Boolean passed=checkCylinderBox(2e-3*(time-.1));
  end CylinderBoxWitnesses;

  model Suite "Plane pairs and the scene tables against the ground wrench; sphere and capsule pairs against analytic cases and at their degenerate poses; two bodies against their pairs; a falling body on both contact models and two colliding bodies"
    RelativePointJacobians relativePointJacobians;
    PaddedConstraintPrefix paddedConstraintPrefix;
    StandaloneGeometry standaloneGeometry;
    BoundsAndMesh boundsAndMesh;
    SurfaceWitnesses surfaceWitnesses;
    SweptSpheres sweptSpheres;
    CapsuleBoxWitnesses capsuleBoxWitnesses;
    SupportPointBlend supportPointBlend;
    CylinderBoxWitnesses cylinderBoxWitnesses;
    ConvexMeshAssembly convexMeshAssembly;
    PlaneSphereAgainstGroundWrench planeSphere;
    SoleAgainstGroundWrench sole;
    CapsuleAndBoxAgainstGroundWrench capsuleAndBox;
    FallingBodies falling;
    SpherePairs spherePairs;
    CapsulePairs capsulePairs;
    CapsuleEdgeCases capsuleEdges;
    BodiesAgainstPairs bodies;
    CollidingBodies colliding;
    SceneTables tables;
    annotation(experiment(StartTime=0,StopTime=0.2,Interval=0.002,Tolerance=1e-8));
  end Suite;
end CollisionTests;
