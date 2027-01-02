within Rumoca;

package MultiBodyLie "MSL MultiBody rewritten on articulated-body connectors (layout and names follow Modelica.Mechanics.MultiBody)"
  import Symmetric = Rumoca.LinearAlgebra.SymmetricMatrix;
  // Conventions (see Interfaces.Frame). Spatial motion {w; v} and force {t; f} are resolved in the frame and taken about
  // its origin; gravity acts on each Body as a force at its centre of mass, world.gravityAcceleration(r) as in MSL. In each
  // connection set exactly one component owns the frame's kinematics (World, a joint's child-side frame, a rigid
  // translation's far frame, a free-flight root Body) and receives the flows; every other component defines its flow
  // contributions (f, t, pA, IA) and dv = 0.
  //
  // Where the speed comes from. The structural cost advantage over Modelica.Mechanics.MultiBody is articulated-body
  // elimination (Featherstone, Rigid Body Dynamics Algorithms, 2008, ch. 7), not Lie-group integration: a free-flight
  // root Body still integrates its quaternion Q as a plain ODE. The Lie-algebraic content is only Featherstone's
  // spatial-vector bookkeeping (Math.crm is the se(3) ad operator) and each joint's Rodrigues rotation
  // (Math.axisRotation, LieGroups.SO3.Dcm.exp_map).
  //
  // How it works. Seen from its parent, every subtree answers an imposed spatial acceleration a with the wrench
  // IA * a + pA, where IA is the subtree's articulated inertia and pA its bias wrench. Frame carries both as flows,
  // so connect() sums sibling subtrees from the leaves inward. A one-degree-of-freedom joint with motion subspace S has
  // generalized-force balance S' f = tau; the other wrench components carry constraint reactions. That fixes the
  // joint's acceleration and removes it from what the parent sees, a rank-one Schur complement (Joints.Revolute, with
  // IAc and pAc the child subtree's IA and pA):
  //   U = IAc * S,  D = S * U + armature,  u = axis.tau - S * pAc,  a = (u - U * (ap + c)) / D
  //   Ia = IAc - U * U' / D,  pa = pAc + Ia * c + U * u / D   (passed to the parent)
  // Nothing pushes back on a free-flight root, so its acceleration is one 6x6 symmetric positive definite solve
  // (Parts.Body), and joint accelerations then follow outward. Equation sorting turns these local equations into one
  // explicit leaf-to-root-to-leaf sweep with constant work per joint. For nonsingular (D > 0), unconstrained tree
  // dynamics with applied forces (contact enters as applied wrenches, as here) the cost grows linearly with the joint
  // count; closed kinematic loops and constraint-based contact need additional solves. Modelica.Mechanics.MultiBody
  // instead keeps the cut forces as unknowns and leaves their elimination to the tool, whose tearing or sparse
  // elimination determines the cost. No measured speed ranking against it is implied here.

  model World "Inertial root and gravity field (no animation)"
    parameter Boolean enableAnimation = true "Ignored: no animation";
    parameter Types.GravityTypes gravityType = Types.GravityTypes.UniformGravity "Type of gravity field";
    parameter Real g = 9.80665 "Gravity constant [m/s2] (MSL default Modelica.Constants.g_n)";
    parameter Real n[3] = {0, -1, 0} "Direction of gravity (MSL default -y)";
    parameter Real mu(unit = "m3/s2") = 3.986004418e14 "Gravity field constant [m3/s2] (MSL default: the earth's)";
    parameter Real gravitySphereDiameter(unit = "m") = 12742000 "Ignored: no animation";
    parameter Real axisLength(unit = "m") = 1 "Ignored: no animation";
    parameter Real nominalLength(unit = "m") = 1 "Ignored: no animation";
    parameter Boolean animateWorld = true "Ignored: no animation";
    // MSL World defaults that component animation inputs bind to (names and formulas as MSL; no animation here).
    parameter Real defaultAxisLength(unit = "m") = nominalLength / 5 "Ignored: no animation";
    parameter Real defaultJointLength(unit = "m") = nominalLength / 10 "Ignored: no animation";
    parameter Real defaultJointWidth(unit = "m") = nominalLength / 20 "Ignored: no animation";
    parameter Real defaultForceLength(unit = "m") = nominalLength / 10 "Ignored: no animation";
    parameter Real defaultForceWidth(unit = "m") = nominalLength / 20 "Ignored: no animation";
    parameter Real defaultBodyDiameter(unit = "m") = nominalLength / 9 "Ignored: no animation";
    parameter Real defaultWidthFraction = 20 "Ignored: no animation";
    parameter Real defaultArrowDiameter(unit = "m") = nominalLength / 40 "Ignored: no animation";
    parameter Real defaultFrameDiameterFraction = 40 "Ignored: no animation";
    parameter Real defaultSpecularCoefficient(min = 0) = 0.7 "Ignored: no animation";
    parameter Real defaultN_to_m(min = 0, unit = "N/m") = 1000 "Ignored: no animation";
    parameter Real defaultNm_to_m(min = 0, unit = "N.m/m") = 1000 "Ignored: no animation";
    parameter Boolean animateGravity = true "Ignored: no animation";
    // As MSL: every Body takes its gravity from this function at its centre of mass, so a redeclared field applies
    // whatever gravityType says.
    replaceable function gravityAcceleration = Forces.Internal.standardGravityAcceleration(gravityType = gravityType, g = g * Modelica.Math.Vectors.normalizeWithAssert(n), mu = mu)
      constrainedby Interfaces.partialGravityAcceleration;
    Interfaces.Frame_b frame_b;
  equation
    Connections.root(frame_b.R);
    frame_b.r_0 = zeros(3);
    frame_b.R.T = identity(3);
    frame_b.R.w = zeros(3);
    frame_b.v = zeros(3);
    frame_b.a = zeros(6);
    frame_b.dI = zeros(21);
    annotation(Documentation(info="<html>
<p>The default uniform gravity is 9.80665 m/s² along negative y. For a z-up model set
<code>n = {0,0,-1}</code>. Choose one gravity convention for the whole assembly. The
animation parameters are present for interface compatibility and do not create a view.</p>
</html>"));
  end World;

  package Frames
    record Orientation "MSL-compatible orientation: T maps world to frame coordinates; w is the angular velocity in frame coordinates"
      Real T[3, 3];
      Real w[3];
      encapsulated function equalityConstraint "Residue of two orientations that should be equal (overconstrained connector)"
        import Rumoca.MultiBodyLie.Frames.Orientation;
        import Rumoca.MultiBodyLie.Frames.orientationResidue;
        input Orientation R1;
        input Orientation R2;
        output Real residue[3];
      algorithm
        residue := orientationResidue(R1.T, R2.T);
      end equalityConstraint;
    end Orientation;

    function orientationResidue "Zero only when T1 and T2 are the same orientation: the rotation vector of the relative rotation"
      // log of T1 T2' (frame_2 -> frame_1): |residue| is the relative angle, pi for an exact half turn. The earlier
      // half-skew form 0.5 (Tr - Tr') was zero for every 180 degree rotation.
      input Real T1[3, 3];
      input Real T2[3, 3];
      output Real residue[3](each unit = "rad");
    algorithm
      residue := LieGroups.SO3.Quat.log_map(LieGroups.SO3.Quat.from_DCM(T1 * transpose(T2)));
    end orientationResidue;

    function resolve1 "Vector resolved in the frame of R -> world"
      input Orientation R;
      input Real v2[3];
      output Real v1[3];
    algorithm
      v1 := transpose(R.T) * v2;
    end resolve1;

    function resolve2 "Vector in world coordinates -> resolved in the frame of R"
      input Orientation R;
      input Real v1[3];
      output Real v2[3];
    algorithm
      v2 := R.T * v1;
    end resolve2;

    // Fixed relative rotations with MSL's formulas (Frames.planarRotation, TransformationMatrices.from_nxy,
    // Frames.axesRotations / TransformationMatrices.axisRotation); only T, since FixedRotation's R_rel is constant.
    function planarRotationT "T of MSL Frames.planarRotation(e, angle): rotate frame 1 into frame 2 about the unit vector e"
      input Real e[3] "Normalized axis of rotation (must have length = 1)";
      input Real angle(unit = "rad") "Rotation angle [rad]";
      output Real T[3, 3];
    algorithm
      T := outerProduct(e, e) + (identity(3) - outerProduct(e, e)) * Modelica.Math.cos(angle) - skew(e) * Modelica.Math.sin(angle);
    end planarRotationT;

    function axisRotationT "T of MSL TransformationMatrices.axisRotation(axis, angle)"
      input Integer axis(min = 1, max = 3);
      input Real angle(unit = "rad") "[rad]";
      output Real T[3, 3];
    algorithm
      T := if axis == 1 then [1, 0, 0; 0, Modelica.Math.cos(angle), Modelica.Math.sin(angle); 0, -Modelica.Math.sin(angle), Modelica.Math.cos(angle)]
           elseif axis == 2 then [Modelica.Math.cos(angle), 0, -Modelica.Math.sin(angle); 0, 1, 0; Modelica.Math.sin(angle), 0, Modelica.Math.cos(angle)]
           else [Modelica.Math.cos(angle), Modelica.Math.sin(angle), 0; -Modelica.Math.sin(angle), Modelica.Math.cos(angle), 0; 0, 0, 1];
    end axisRotationT;

    function axesRotationsT "T of MSL Frames.axesRotations(sequence, angles)"
      input Integer sequence[3](min = {1, 1, 1}, max = {3, 3, 3}) = {1, 2, 3};
      input Real angles[3](each unit = "rad") "[rad]";
      output Real T[3, 3];
    algorithm
      T := axisRotationT(sequence[3], angles[3]) * axisRotationT(sequence[2], angles[2]) * axisRotationT(sequence[1], angles[1]);
    end axesRotationsT;

    function from_nxyT "T of MSL TransformationMatrices.from_nxy(n_x, n_y), including its degenerate-input fallbacks"
      input Real n_x[3] "Vector in direction of x-axis of frame 2, resolved in frame 1";
      input Real n_y[3] "Vector in direction of y-axis of frame 2, resolved in frame 1";
      output Real T[3, 3];
    protected
      Real e_x[3] = if Modelica.Math.Vectors.length(n_x) < 1e-10 then {1, 0, 0} else Modelica.Math.Vectors.normalize(n_x);
      Real e_y[3] = if Modelica.Math.Vectors.length(n_y) < 1e-10 then {0, 1, 0} else Modelica.Math.Vectors.normalize(n_y);
      Real n_z_aux[3] = cross(e_x, e_y);
      Real n_y_aux[3] = if n_z_aux * n_z_aux > 1.0e-6 then e_y else if abs(e_x[1]) > 1.0e-6 then {0, 1, 0} else {1, 0, 0};
      Real e_z_aux[3] = cross(e_x, n_y_aux);
      Real e_z[3] = Modelica.Math.Vectors.normalize(e_z_aux);
    algorithm
      T := {e_x, cross(e_z, e_x), e_z};
    end from_nxyT;
    annotation(Documentation(info="<html>
<p>The matrix <code>T</code> maps world components into frame coordinates. Use
<a href=\"modelica://Rumoca.MultiBodyLie.Frames.resolve2\">resolve2</a> to express a
world vector in the frame and
<a href=\"modelica://Rumoca.MultiBodyLie.Frames.resolve1\">resolve1</a> for the reverse
direction. Angular velocity in <code>Orientation.w</code> is already in frame
coordinates.</p>
</html>"));
  end Frames;

  package Types
    type GravityTypes = enumeration(NoGravity "No gravity field", UniformGravity "Uniform gravity field", PointGravity "Point gravity field");
    type ResolveInFrameB = enumeration(world "Resolve in world frame", frame_b "Resolve in frame_b", frame_resolve "Resolve in frame_resolve (unsupported)");
    type RotationTypes = enumeration(RotationAxis "Rotating frame_a around an angle with a fixed axis", TwoAxesVectors "Resolve two vectors of frame_b in frame_a", PlanarRotationSequence "Planar rotation sequence") "MSL Types.RotationTypes";
    annotation(Documentation(info="<html>
<p>These enumerations select the gravity field, force coordinates and fixed rotation
convention. For external loads choose world or <code>frame_b</code> coordinates. The
<code>frame_resolve</code> option is unsupported.</p>
</html>"));
  end Types;

  package Interfaces
    connector Frame "MSL Frame variables plus the articulated-body quantities, balanced pairwise"
      Real r_0[3] "Origin, world";
      Frames.Orientation R;
      flow Real f[3] "Cut force on the component, frame";
      flow Real t[3] "Cut torque on the component about the origin, frame";
      Real v[3] "Velocity of the origin, frame";
      flow Real dv[3] "Balances v; zero for every non-owner";
      Real a[6] "Spatial acceleration, frame";
      flow Real pA[6] "Bias wrench contribution";
      Real dI[21] "Balances IA; no physics, zero";
      flow Real IA[21] "Articulated inertia contribution, symmetric 6x6 packed (SymmetricMatrix.pack)";
    end Frame;
    connector Frame_a = Frame;
    connector Frame_b = Frame;

    partial function partialGravityAcceleration "Interface of world.gravityAcceleration (MSL name)"
      input Real r[3](each unit = "m") "Position from the world frame to the point, world";
      output Real gravity[3](each unit = "m/s2") "Gravity acceleration at r, world";
    end partialGravityAcceleration;
    annotation(Documentation(info="<html>
<p>In <a href=\"modelica://Rumoca.MultiBodyLie.Interfaces.Frame\">Frame</a> the origin is
given in world coordinates, while cut force and torque use frame axes. Connect frames
at a common point. Use
<a href=\"modelica://Rumoca.MultiBodyLie.Parts.FixedTranslation\">FixedTranslation</a>
to model a nonzero offset.</p>
</html>"));
  end Interfaces;

  package Math
    function skew "Skew-symmetric cross-product matrix: skew(a) * b = cross(a, b)"
      input Real a[3];
      output Real S[3, 3];
    algorithm
      S := LieGroups.SO3.Quat.wedge(a);
    end skew;

    function axisRotation "Parent <- child rotation by angle about unit axis n (Rodrigues)"
      input Real n[3];
      input Real angle;
      output Real R[3, 3];
    algorithm
      R := LieGroups.SO3.Dcm.exp_map(n * angle);
    end axisRotation;

    function crm "Spatial motion cross product matrix: crm(V) * m = V x m"
      input Real V[6];
      output Real X[6, 6];
    algorithm
      X := zeros(6, 6);
      X[1:3, 1:3] := LieGroups.SO3.Quat.wedge(V[1:3]);
      X[4:6, 1:3] := LieGroups.SO3.Quat.wedge(V[4:6]);
      X[4:6, 4:6] := LieGroups.SO3.Quat.wedge(V[1:3]);
    end crm;

    function motionTransform "Spatial transform parent -> child: child <- parent rotation E, child origin at r (parent coordinates)"
      input Real E[3, 3];
      input Real r[3];
      output Real X[6, 6];
    algorithm
      X := zeros(6, 6);
      X[1:3, 1:3] := E;
      X[4:6, 1:3] := -E * LieGroups.SO3.Quat.wedge(r);
      X[4:6, 4:6] := E;
    end motionTransform;

    function translateInertia "X' S X for the pure translation X = motionTransform(identity(3), r), on packed symmetric 6x6"
      // With S = [A, B; B', C] and X = [I, 0; -[r]x, I]: C' = C, B' = B + [r]x C, A' = A + [r]x B' - B [r]x - [r]x C [r]x.
      // About 110 multiplications instead of two dense 6x6 products.
      input Real p[21];
      input Real r[3];
      output Real q[21];
    protected
      Real A[3, 3] = {{p[1], p[2], p[3]}, {p[2], p[7], p[8]}, {p[3], p[8], p[12]}};
      Real B[3, 3] = {{p[4], p[5], p[6]}, {p[9], p[10], p[11]}, {p[13], p[14], p[15]}};
      Real C[3, 3] = {{p[16], p[17], p[18]}, {p[17], p[19], p[20]}, {p[18], p[20], p[21]}};
      Real rx[3, 3] = LieGroups.SO3.Quat.wedge(r);
      Real rxC[3, 3] = rx * C;
      Real Bn[3, 3] = B + rxC;
      Real An[3, 3] = A + rx * transpose(B) - B * rx - rxC * rx;
    algorithm
      q := {An[1, 1], An[1, 2], An[1, 3], Bn[1, 1], Bn[1, 2], Bn[1, 3], An[2, 2], An[2, 3], Bn[2, 1], Bn[2, 2], Bn[2, 3],
            An[3, 3], Bn[3, 1], Bn[3, 2], Bn[3, 3], p[16], p[17], p[18], p[19], p[20], p[21]};
    end translateInertia;

    function rotateInertia "X' S X for the pure rotation X = motionTransform(R, zeros(3)) = diag(R, R), on packed symmetric 6x6"
      // Blockwise: A' = R' A R, B' = R' B R, C' = R' C R (four 3x3 congruences instead of two dense 6x6 products).
      input Real p[21];
      input Real R[3, 3];
      output Real q[21];
    protected
      Real A[3, 3] = transpose(R) * {{p[1], p[2], p[3]}, {p[2], p[7], p[8]}, {p[3], p[8], p[12]}} * R;
      Real B[3, 3] = transpose(R) * {{p[4], p[5], p[6]}, {p[9], p[10], p[11]}, {p[13], p[14], p[15]}} * R;
      Real C[3, 3] = transpose(R) * {{p[16], p[17], p[18]}, {p[17], p[19], p[20]}, {p[18], p[20], p[21]}} * R;
    algorithm
      q := {A[1, 1], A[1, 2], A[1, 3], B[1, 1], B[1, 2], B[1, 3], A[2, 2], A[2, 3], B[2, 1], B[2, 2], B[2, 3],
            A[3, 3], B[3, 1], B[3, 2], B[3, 3], C[1, 1], C[1, 2], C[1, 3], C[2, 2], C[2, 3], C[3, 3]};
    end rotateInertia;

    function spatialInertia "Spatial inertia about the frame origin of mass m at c with inertia I about the centre of mass"
      input Real m;
      input Real c[3];
      input Real I[3, 3];
      output Real Is[6, 6];
    protected
      Real cx[3, 3] = LieGroups.SO3.Quat.wedge(c);
    algorithm
      Is := zeros(6, 6);
      Is[1:3, 1:3] := I + m * cx * transpose(cx);
      Is[1:3, 4:6] := m * cx;
      Is[4:6, 1:3] := m * transpose(cx);
      Is[4:6, 4:6] := m * identity(3);
    end spatialInertia;

    function validPrincipalInertia "Whether the mass and principal moments describe a physical rigid body"
      input Real mass(unit="kg");
      input Real principal[3](each unit="kg.m2");
      output Boolean valid;
    protected
      Real largest;
      Real smallest;
      Real middle;
    algorithm
      valid := false;
      if not (mass >= 0 and 1/(1+mass) > 0) then
        return;
      end if;
      for i in 1:3 loop
        if not (principal[i] >= 0 and 1/(1+principal[i]) > 0) then
          return;
        end if;
      end for;
      largest := max(principal);
      smallest := min(principal);
      middle := max(min(principal[1],principal[2]),
        min(max(principal[1],principal[2]),principal[3]));
      // This form checks the triangle without overflowing the sum of two moments.
      valid := (mass > 0 or largest == 0) and largest-middle <= smallest;
    end validPrincipalInertia;

    function principalSpatialInertia "Spatial inertia from the checked mass properties of a principal frame"
      input Real mass(unit="kg");
      input Real center[3](each unit="m") "Centre of mass in body coordinates";
      input Real orientation[4] "Unit principal-to-body quaternion, scalar first";
      input Real principal[3](each unit="kg.m2") "Principal inertia about the centre of mass";
      output Real inertia[6,6];
    protected
      Real rotation[3,3];
    algorithm
      assert(validPrincipalInertia(mass,principal),"Invalid mass or principal inertia moments");
      rotation := LieGroups.SO3.Quat.to_DCM(orientation);
      inertia := spatialInertia(mass,center,rotation*diagonal(principal)*transpose(rotation));
    end principalSpatialInertia;


    function quaternionToT "World -> frame rotation matrix of a quaternion {w, x, y, z} (frame -> world rotation)"
      input Real Q[4];
      output Real T[3, 3];
    algorithm
      T := transpose(LieGroups.SO3.Quat.to_DCM(LieGroups.SO3.Quat.normalize(Q)));
    end quaternionToT;

    function revoluteTreePose "Body origins and rotations in world coordinates for a free-root revolute tree"
      input Integer parent[:] "Body 1 is the root; each other parent precedes its children";
      input Real offset[size(parent,1)-1,3](each unit="m") "Joint origin in its parent body";
      input Real mount[size(parent,1)-1,3,3] "Joint mount to parent body rotation";
      input Real axis[size(parent,1)-1,3] "Unit hinge axes in the mount frames";
      input Real angle[size(parent,1)-1](each unit="rad");
      input Real rootPosition[3](each unit="m");
      input Real rootRotation[3,3] "Root body to world rotation";
      input Real jointRotations[size(parent,1)-1,3,3] = {axisRotation(axis[i,:], angle[i]) for i in 1:size(parent,1)-1}
        "Optional local revolute rotations already computed for dynamics";
      output Real position[size(parent,1),3](each unit="m");
      output Real rotation[size(parent,1),3,3] "Body to world rotations";
    protected
      Integer p;
    algorithm
      assert(size(parent,1) >= 1, "Expected a root body");
      assert(parent[1] == 0, "The root must have parent zero");
      position := zeros(size(parent,1),3);
      rotation := zeros(size(parent,1),3,3);
      position[1,:] := rootPosition;
      rotation[1,:,:] := rootRotation;
      for i in 2:size(parent,1) loop
        p := parent[i];
        assert(p > 0 and p < i, "Body data must be a parent-first tree");
        position[i,:] := position[p,:] + rotation[p,:,:] * offset[i-1,:];
        rotation[i,:,:] := rotation[p,:,:] * mount[i-1,:,:] * jointRotations[i-1,:,:];
      end for;
    end revoluteTreePose;

    function floatingTreeMassBias "CRBA mass and RNEA bias for a free root and revolute tree"
      input Integer parent[:] "Root is body 1 with parent 0; every other parent precedes its child";
      input Real offset[size(parent, 1) - 1, 3](each unit = "m") "Parent-frame vector to each joint origin [m]";
      input Real fixedRotation[size(parent, 1) - 1, 3, 3] "Joint-mount frame -> parent-body rotation";
      input Real axis[size(parent, 1) - 1, 3] "Joint axis in its mount frame; normalized as in Revolute";
      input Real angle[size(parent, 1) - 1](each unit = "rad");
      input Real speed[size(parent, 1) + 5] "Root {w; v} in body coordinates, then relative joint speeds";
      input Real inertia[size(parent, 1), 6, 6] "Body spatial inertias about their frame origins";
      input Real armature[size(parent, 1) - 1](each unit = "kg.m2") "Reflected joint inertias, nonnegative";
      input Real gravityBody[3](each unit = "m/s2") "World gravity resolved in root-body coordinates";
      input Boolean reuseUnitJointRotations = false "Use the supplied rotations for exactly unit axes";
      input Real jointRotations[size(parent, 1) - 1, 3, 3] = zeros(size(parent, 1) - 1, 3, 3)
        "Optional axisRotation(axis[i,:], angle[i]) results already computed for kinematics";
      output Real massMatrix[size(parent, 1) + 5, size(parent, 1) + 5];
      output Real bias[size(parent, 1) + 5] "Coriolis, centrifugal and gravity efforts";
    protected
      Integer n = size(parent, 1);
      Real transform[size(parent, 1), 6, 6];
      Real subspace[size(parent, 1), 6];
      Real velocity[size(parent, 1), 6];
      Real biasAcceleration[size(parent, 1), 6];
      Real wrench[size(parent, 1), 6];
      Real composite[size(parent, 1), 6, 6];
      Real axisSquared;
      Real unitAxis[3];
      Real jointRotation[3, 3];
      Real childFromParent[3, 3];
      Real force[6];
      Integer ancestor;
      Integer dof;
    algorithm
      assert(n >= 1, "floatingTreeDynamics needs a floating root");
      assert(parent[1] == 0, "floatingTreeDynamics root parent must be zero");
      massMatrix := zeros(n + 5, n + 5);
      bias := zeros(n + 5);
      transform := zeros(n, 6, 6);
      subspace := zeros(n, 6);
      velocity := zeros(n, 6);
      biasAcceleration := zeros(n, 6);
      wrench := zeros(n, 6);
      composite := inertia;
      unitAxis := zeros(3);
      childFromParent := identity(3);
      force := zeros(6);
      ancestor := 1;
      dof := 1;
      transform[1, :, :] := identity(6);
      velocity[1, :] := speed[1:6];
      biasAcceleration[1, :] := cat(1, zeros(3), -gravityBody);

      // One outward pass, in exactly the component library's local frames.
      for i in 2:n loop
        assert(parent[i] >= 1 and parent[i] < i, "floatingTreeDynamics parents must precede children");
        axisSquared := axis[i - 1, :] * axis[i - 1, :];
        assert(axisSquared > 0, "floatingTreeDynamics joint axis must be nonzero");
        assert(armature[i - 1] >= 0, "floatingTreeDynamics armature must be nonnegative");
        // Division by exactly one leaves each component unchanged.
        if reuseUnitJointRotations and axisSquared == 1 then
          unitAxis := axis[i - 1, :];
          jointRotation := jointRotations[i - 1, :, :];
        else
          unitAxis := axis[i - 1, :] / sqrt(axisSquared);
          jointRotation := axisRotation(unitAxis, angle[i - 1]);
        end if;
        childFromParent := transpose(jointRotation) * transpose(fixedRotation[i - 1, :, :]);
        transform[i, :, :] := motionTransform(childFromParent, offset[i - 1, :]);
        subspace[i, :] := cat(1, unitAxis, zeros(3));
        velocity[i, :] := transform[i, :, :] * velocity[parent[i], :] + subspace[i, :] * speed[i + 5];
        biasAcceleration[i, :] := transform[i, :, :] * biasAcceleration[parent[i], :]
          + crm(velocity[i, :]) * (subspace[i, :] * speed[i + 5]);
      end for;

      // RNEA with zero generalized acceleration; no contact or per-body loads.
      for i in 1:n loop
        wrench[i, :] := inertia[i, :, :] * biasAcceleration[i, :]
          - transpose(crm(velocity[i, :])) * (inertia[i, :, :] * velocity[i, :]);
      end for;
      for i in n:-1:2 loop
        bias[i + 5] := subspace[i, :] * wrench[i, :];
        wrench[parent[i], :] := wrench[parent[i], :] + transpose(transform[i, :, :]) * wrench[i, :];
        composite[parent[i], :, :] := composite[parent[i], :, :]
          + transpose(transform[i, :, :]) * composite[i, :, :] * transform[i, :, :];
      end for;
      bias[1:6] := wrench[1, :];

      // CRBA: propagate each joint's composite momentum to its ancestors.
      massMatrix[1:6, 1:6] := composite[1, :, :];
      for i in 2:n loop
        dof := i + 5;
        force := composite[i, :, :] * subspace[i, :];
        massMatrix[dof, dof] := subspace[i, :] * force + armature[i - 1];
        ancestor := i;
        for depth in 1:n loop
          if ancestor > 1 then
            force := transpose(transform[ancestor, :, :]) * force;
            ancestor := parent[ancestor];
            if ancestor > 1 then
              massMatrix[ancestor + 5, dof] := subspace[ancestor, :] * force;
              massMatrix[dof, ancestor + 5] := massMatrix[ancestor + 5, dof];
            else
              massMatrix[1:6, dof] := force;
              massMatrix[dof, 1:6] := force;
            end if;
          end if;
        end for;
      end for;
    end floatingTreeMassBias;

    function floatingTreeDynamics "Free acceleration, mass and bias for a floating revolute tree"
      input Integer parent[:] "Root is body 1 with parent 0; every other parent precedes its child";
      input Real offset[size(parent, 1) - 1, 3](each unit = "m");
      input Real fixedRotation[size(parent, 1) - 1, 3, 3];
      input Real axis[size(parent, 1) - 1, 3];
      input Real angle[size(parent, 1) - 1](each unit = "rad");
      input Real speed[size(parent, 1) + 5];
      input Real inertia[size(parent, 1), 6, 6];
      input Real armature[size(parent, 1) - 1](each unit = "kg.m2");
      input Real gravityBody[3](each unit = "m/s2");
      input Real effort[size(parent, 1) + 5] "Root-body {torque; force}, then shaft torques BEFORE armature";
      output Real massMatrix[size(parent, 1) + 5, size(parent, 1) + 5];
      output Real bias[size(parent, 1) + 5] "Coriolis, centrifugal and gravity efforts";
      output Real acceleration[size(parent, 1) + 5] "Body-coordinate derivative of root {w; v}, then joint accelerations";
    algorithm
      (massMatrix, bias) := floatingTreeMassBias(parent, offset, fixedRotation, axis, angle, speed,
        inertia, armature, gravityBody);
      acceleration := Rumoca.LinearAlgebra.SymmetricMatrix.solveDenseVector(massMatrix, effort - bias);
      annotation(Documentation(info = "<html><p>Free-root tree dynamics by the composite rigid-body and recursive Newton-Euler algorithms (Featherstone, <i>Rigid Body Dynamics Algorithms</i>, 2008). It reuses this package's spatial transforms and cross products; it does not change the component dynamics or select an integrator.</p><p>Body 1 is free, and each following body has one revolute joint. The generalized ordering is root angular velocity, root linear velocity, then joints in body order. Root velocities and their coordinate derivatives are resolved in the root body. Thus world linear acceleration is <code>transpose(T)*(acceleration[4:6] + cross(w,v))</code>, where T maps world to root coordinates. Fixed rotations map the joint-mount frame to the parent body; offsets are resolved in the parent body. Spatial inertia is about each body's frame origin, as returned by <a href=\"modelica://Rumoca.MultiBodyLie.Math.spatialInertia\">spatialInertia</a>.</p><p>The first six effort entries are a wrench at the root origin. Joint effort is applied shaft torque before reflected armature acceleration, not the component's net <code>tau</code>. Other body loads and contacts are absent. Inputs require a topologically ordered tree, valid rotations and positive-definite physical inertia; no regularization or invented inertia is supplied. The dense mass output is intended for subsequent contact construction, not as a replacement for the existing articulated-body component pass.</p></html>"));
    end floatingTreeDynamics;
    annotation(Documentation(info="<html>
<p>Spatial motion vectors store angular velocity first and linear velocity second. The
matching wrench order is torque then force. For a change of frame use
<a href=\"modelica://Rumoca.MultiBodyLie.Math.motionTransform\">motionTransform</a> with
the child origin expressed in parent coordinates and a rotation from parent to child.</p>
</html>"));
  end Math;

  package Parts
    model Body "Rigid body at frame_a; a free-flight root when nothing roots its frame (MSL names)"
      outer MultiBodyLie.World world;
      Interfaces.Frame_a frame_a;
      parameter Boolean animation = true "Ignored: no animation";
      parameter Real r_CM[3] = zeros(3);
      // MSL animation surface (names, variability and default bindings as MSL Parts.Body; values ignored).
      parameter Real sphereDiameter(unit = "m") = world.defaultBodyDiameter "Ignored: no animation";
      input Integer sphereColor[3] = {0, 128, 255} "Ignored: no animation (MSL Types.Defaults.BodyColor)";
      parameter Real cylinderDiameter(unit = "m") = sphereDiameter / 3 "Ignored: no animation (MSL Types.Defaults.BodyCylinderDiameterFraction = 3)";
      input Integer cylinderColor[3] = sphereColor "Ignored: no animation";
      input Real specularCoefficient = world.defaultSpecularCoefficient "Ignored: no animation";
      parameter Real m = 1;
      parameter Real I_11 = 0.001, I_22 = 0.001, I_33 = 0.001, I_21 = 0, I_31 = 0, I_32 = 0;
      parameter Boolean angles_fixed = false "Fix the initial orientation of frame_a";
      parameter Real angles_start[3](each unit = "rad") = zeros(3) "Initial rotations about sequence_start";
      parameter Integer sequence_start[3] = {1, 2, 3} "Axes rotating the world frame into frame_a";
      final parameter Real T_start[3, 3] = Frames.axesRotationsT(sequence_start, angles_start);
      final parameter Real Q_start[4] = LieGroups.SO3.Quat.from_DCM(transpose(T_start));
      parameter Boolean w_0_fixed = false "Root only: fix the start angular velocity";
      parameter Real w_0_start[3] = zeros(3);
      final parameter Real Is[6, 6] = Math.spatialInertia(m, r_CM, {{I_11, I_21, I_31}, {I_21, I_22, I_32}, {I_31, I_32, I_33}});
      Real r_0[3](start = zeros(3)) "Origin of frame_a, world";
      Real v_0[3](start = zeros(3)) "Velocity of frame_a's origin, world";
      Real a_0[3] "Acceleration of frame_a's origin, world";
      Real w_a[3](start = w_0_start, each fixed = w_0_fixed) "Angular velocity, frame_a";
      Real Q[4](start = Q_start) "Root orientation, frame -> world quaternion";
      // Gravity in a binding: the same expression in the equation section read the World class default instead of the
      // inner modifier under rumoca b3afe4cb (reported, unminimised).
      Real g_0[3](each unit = "m/s2") = world.gravityAcceleration(frame_a.r_0 + transpose(frame_a.R.T) * r_CM) "Gravity acceleration at the centre of mass, world (MSL name)";
    protected
      Real V[6] = cat(1, frame_a.R.w, frame_a.v);
      Real h[6] = Is * V "Spatial momentum";
      Real gF[3] = m * (frame_a.R.T * g_0) "Gravity force, frame_a";
      Real bias[6] = cat(1, cross(V[1:3], h[1:3]) + cross(V[4:6], h[4:6]) - cross(r_CM, gF), cross(V[1:3], h[4:6]) - gF) "v x* (I v) minus the gravity wrench about the origin";
    initial equation
      // As MSL: angles_fixed fixes frame_a's orientation whichever body the tool picks as the root
      if angles_fixed then
        if Connections.isRoot(frame_a.R) then
          Q = Q_start;
        else
          zeros(3) = Frames.orientationResidue(frame_a.R.T, T_start) "unambiguous: a half turn is not a solution";
        end if;
      elseif Connections.isRoot(frame_a.R) then
        // Fix the quaternion's free scale, so that orientation constraints set elsewhere in the tree (a non-root
        // angles_fixed body) determine Q instead of leaving a null direction in the initial solve.
        Q * Q = 1;
      end if;
    equation
      Connections.potentialRoot(frame_a.R);
      if Connections.isRoot(frame_a.R) then
        frame_a.r_0 = r_0;
        frame_a.R.T = Math.quaternionToT(Q);
        frame_a.R.w = w_a;
        frame_a.v = frame_a.R.T * v_0;
        frame_a.dI = zeros(21);
        frame_a.a = -Rumoca.LinearAlgebra.SymmetricMatrix.solveDenseVector(Is - Rumoca.LinearAlgebra.SymmetricMatrix.unpack(6, frame_a.IA), bias - frame_a.pA) "explicit: the whole tree's articulated inertia at the root";
        der(r_0) = v_0;
        der(Q) = LieGroups.SO3.Quat.kinematics(Q, w_a);
        der(w_a) = frame_a.a[1:3];
        der(v_0) = a_0;
      else
        frame_a.IA = Rumoca.LinearAlgebra.SymmetricMatrix.pack(Is);
        frame_a.pA = bias;
        frame_a.dv = zeros(3);
        cat(1, frame_a.t, frame_a.f) = Is * frame_a.a + bias;
        r_0 = frame_a.r_0;
        v_0 = transpose(frame_a.R.T) * frame_a.v;
        w_a = frame_a.R.w;
        Q = {1, 0, 0, 0};
      end if;
      a_0 = transpose(frame_a.R.T) * (frame_a.a[4:6] + cross(frame_a.R.w, frame_a.v));
    end Body;

    model FixedTranslation "Rigid offset r from frame_a to frame_b (frame_a coordinates); either direction"
      Interfaces.Frame_a frame_a;
      Interfaces.Frame_b frame_b;
      parameter Boolean animation = true "Ignored: no animation";
      parameter Real r[3] = zeros(3);
    equation
      // Pure translation: X a = {a1, a2 - r x a1}, X' p = {p1 + r x p2, p2}, X' S X by Math.translateInertia.
      Connections.branch(frame_a.R, frame_b.R);
      if Connections.rooted(frame_a.R) then
        frame_b.r_0 = frame_a.r_0 + transpose(frame_a.R.T) * r;
        frame_b.R.T = frame_a.R.T;
        frame_b.R.w = frame_a.R.w;
        frame_b.v = frame_a.v + cross(frame_a.R.w, r);
        frame_b.a = cat(1, frame_a.a[1:3], frame_a.a[4:6] - cross(r, frame_a.a[1:3]));
        frame_b.dI = zeros(21);
        frame_a.IA = -Math.translateInertia(frame_b.IA, r);
        frame_a.pA = -cat(1, frame_b.pA[1:3] + cross(r, frame_b.pA[4:6]), frame_b.pA[4:6]);
        cat(1, frame_a.t, frame_a.f) = Rumoca.LinearAlgebra.SymmetricMatrix.unpack(6, frame_a.IA) * frame_a.a + frame_a.pA;
        frame_a.dv = zeros(3);
      else
        frame_a.r_0 = frame_b.r_0 - transpose(frame_b.R.T) * r;
        frame_a.R.T = frame_b.R.T;
        frame_a.R.w = frame_b.R.w;
        frame_a.v = frame_b.v - cross(frame_b.R.w, r);
        frame_a.a = cat(1, frame_b.a[1:3], frame_b.a[4:6] + cross(r, frame_b.a[1:3]));
        frame_a.dI = zeros(21);
        frame_b.IA = -Math.translateInertia(frame_a.IA, -r);
        frame_b.pA = -cat(1, frame_a.pA[1:3] - cross(r, frame_a.pA[4:6]), frame_a.pA[4:6]);
        cat(1, frame_b.t, frame_b.f) = Rumoca.LinearAlgebra.SymmetricMatrix.unpack(6, frame_b.IA) * frame_b.a + frame_b.pA;
        frame_b.dv = zeros(3);
      end if;
    end FixedTranslation;

    model FixedRotation "Fixed translation r followed by a fixed rotation R_rel of frame_b with respect to frame_a; either direction (MSL names)"
      // MSL Parts.FixedRotation: frame_b.r_0 = frame_a.r_0 + resolve1(frame_a.R, r), frame_b.R = absoluteRotation(frame_a.R, R_rel).
      // Articulated form: X = diag(E, E) X_trans(r) with E = R_rel.T (frame_b <- frame_a), so
      // X a = {E a1, E (a2 - r x a1)}, X' p = {E'p1 + r x E'p2, E'p2}, X' S X = translateInertia(rotateInertia(S, E), r).
      // R_rel is built with MSL's own formulas (Frames.planarRotationT, from_nxyT, axesRotationsT below).
      outer MultiBodyLie.World world;
      Interfaces.Frame_a frame_a;
      Interfaces.Frame_b frame_b;
      parameter Boolean animation = true "Ignored: no animation";
      parameter Real r[3](each unit = "m") = {0, 0, 0} "Vector from frame_a to frame_b resolved in frame_a";
      parameter Types.RotationTypes rotationType = Types.RotationTypes.RotationAxis "Type of rotation description";
      parameter Real n[3] = {1, 0, 0} "Axis of rotation in frame_a (= same as in frame_b)";
      parameter Real angle(unit = "deg") = 0 "Angle to rotate frame_a around axis n into frame_b [deg]";
      parameter Real n_x[3] = {1, 0, 0} "Vector along x-axis of frame_b resolved in frame_a";
      parameter Real n_y[3] = {0, 1, 0} "Vector along y-axis of frame_b resolved in frame_a";
      parameter Integer sequence[3](min = {1, 1, 1}, max = {3, 3, 3}) = {1, 2, 3} "Sequence of rotations";
      parameter Real angles[3](each unit = "deg") = {0, 0, 0} "Rotation angles around the axes defined in 'sequence' [deg]";
      parameter String shapeType = "cylinder" "Ignored: no animation";
      parameter Real r_shape[3](each unit = "m") = {0, 0, 0} "Ignored: no animation";
      parameter Real lengthDirection[3] = Modelica.Units.Conversions.to_unit1(r - r_shape) "Ignored: no animation";
      parameter Real widthDirection[3] = {0, 1, 0} "Ignored: no animation";
      parameter Real length(unit = "m") = Modelica.Math.Vectors.length(r - r_shape) "Ignored: no animation";
      parameter Real width(unit = "m") = length / world.defaultWidthFraction "Ignored: no animation";
      parameter Real height(unit = "m") = width "Ignored: no animation";
      parameter Real extra = 0.0 "Ignored: no animation";
      input Integer color[3] = {155, 155, 155} "Ignored: no animation (MSL Types.Defaults.RodColor)";
      input Real specularCoefficient = world.defaultSpecularCoefficient "Ignored: no animation";
      final parameter Frames.Orientation R_rel = Frames.Orientation(
        T = if rotationType == Types.RotationTypes.RotationAxis then
              Frames.planarRotationT(Modelica.Math.Vectors.normalizeWithAssert(n), Modelica.Units.Conversions.from_deg(angle))
            elseif rotationType == Types.RotationTypes.TwoAxesVectors then Frames.from_nxyT(n_x, n_y)
            else Frames.axesRotationsT(sequence, Modelica.Units.Conversions.from_deg(angles)),
        w = zeros(3)) "Fixed rotation object from frame_a to frame_b";
    protected
      final parameter Real E[3, 3] = R_rel.T "frame_b <- frame_a";
      final parameter Real r_b[3] = -E * r "Origin of frame_a seen from frame_b, frame_b coordinates";
    equation
      Connections.branch(frame_a.R, frame_b.R);
      assert(cardinality(frame_a) > 0 or cardinality(frame_b) > 0, "Neither connector frame_a nor frame_b of FixedRotation object is connected");
      if Connections.rooted(frame_a.R) then
        frame_b.r_0 = frame_a.r_0 + transpose(frame_a.R.T) * r;
        frame_b.R.T = E * frame_a.R.T;
        frame_b.R.w = E * frame_a.R.w;
        frame_b.v = E * (frame_a.v + cross(frame_a.R.w, r));
        frame_b.a = cat(1, E * frame_a.a[1:3], E * (frame_a.a[4:6] - cross(r, frame_a.a[1:3])));
        frame_b.dI = zeros(21);
        frame_a.IA = -Math.translateInertia(Math.rotateInertia(frame_b.IA, E), r);
        frame_a.pA = -cat(1, transpose(E) * frame_b.pA[1:3] + cross(r, transpose(E) * frame_b.pA[4:6]), transpose(E) * frame_b.pA[4:6]);
        cat(1, frame_a.t, frame_a.f) = Rumoca.LinearAlgebra.SymmetricMatrix.unpack(6, frame_a.IA) * frame_a.a + frame_a.pA;
        frame_a.dv = zeros(3);
      else
        frame_a.r_0 = frame_b.r_0 + transpose(frame_b.R.T) * r_b;
        frame_a.R.T = transpose(E) * frame_b.R.T;
        frame_a.R.w = transpose(E) * frame_b.R.w;
        frame_a.v = transpose(E) * (frame_b.v + cross(frame_b.R.w, r_b));
        frame_a.a = cat(1, transpose(E) * frame_b.a[1:3], transpose(E) * (frame_b.a[4:6] - cross(r_b, frame_b.a[1:3])));
        frame_a.dI = zeros(21);
        frame_b.IA = -Math.translateInertia(Math.rotateInertia(frame_a.IA, transpose(E)), r_b);
        frame_b.pA = -cat(1, E * frame_a.pA[1:3] + cross(r_b, E * frame_a.pA[4:6]), E * frame_a.pA[4:6]);
        cat(1, frame_b.t, frame_b.f) = Rumoca.LinearAlgebra.SymmetricMatrix.unpack(6, frame_b.IA) * frame_b.a + frame_b.pA;
        frame_b.dv = zeros(3);
      end if;
    end FixedRotation;

    model BodyShape "Rigid body with frame_a and frame_b (r from a to b) and mass at r_CM (MSL names)"
      Interfaces.Frame_a frame_a;
      Interfaces.Frame_b frame_b;
      parameter Boolean animation = true "Ignored: no animation";
      parameter Real r[3] = zeros(3);
      parameter Real r_CM[3] = zeros(3);
      parameter Real m = 1;
      parameter Real I_11 = 0.001, I_22 = 0.001, I_33 = 0.001, I_21 = 0, I_31 = 0, I_32 = 0;
      Real r_0[3] "Origin of frame_a, world";
      Real v_0[3] "Velocity of frame_a's origin, world";
      Real a_0[3];
      FixedTranslation frameTranslation(r = r);
      Body body(r_CM = r_CM, m = m, I_11 = I_11, I_22 = I_22, I_33 = I_33, I_21 = I_21, I_31 = I_31, I_32 = I_32);
    equation
      r_0 = frame_a.r_0;
      v_0 = body.v_0;
      a_0 = body.a_0;
      connect(frame_a, frameTranslation.frame_a);
      connect(frame_b, frameTranslation.frame_b);
      connect(frame_a, body.frame_a);
    end BodyShape;

    model BodyBox "Rigid body with box shape; mass and inertia from box data and density (MSL names)"
      // MSL Parts.BodyBox: a FixedTranslation r from frame_a to frame_b plus a Body at frame_a, with
      // m = density length (width height - innerWidth innerHeight), r_CM = r_shape + normalize(lengthDirection) length/2 and
      // I = resolveDyade1(from_nxy(r, widthDirection), diag(...)/12), all with MSL's formulas.
      outer MultiBodyLie.World world;
      Interfaces.Frame_a frame_a;
      Interfaces.Frame_b frame_b;
      parameter Boolean animation = true "Ignored: no animation";
      parameter Real r[3](start = {0.1, 0, 0}, each unit = "m") "Vector from frame_a to frame_b resolved in frame_a";
      parameter Real r_shape[3](each unit = "m") = {0, 0, 0} "Vector from frame_a to box origin, resolved in frame_a";
      parameter Real lengthDirection[3] = Modelica.Units.Conversions.to_unit1(r - r_shape) "Vector in length direction of box, resolved in frame_a";
      parameter Real widthDirection[3] = {0, 1, 0} "Vector in width direction of box, resolved in frame_a";
      parameter Real length(unit = "m") = Modelica.Math.Vectors.length(r - r_shape) "Length of box";
      parameter Real width(unit = "m") = length / world.defaultWidthFraction "Width of box";
      parameter Real height(unit = "m") = width "Height of box";
      parameter Real innerWidth(unit = "m") = 0 "Width of inner box surface (0 <= innerWidth <= width)";
      parameter Real innerHeight(unit = "m") = innerWidth "Height of inner box surface (0 <= innerHeight <= height)";
      parameter Real density(unit = "kg/m3") = 7700 "Density of box [kg/m3]";
      input Integer color[3] = {0, 128, 255} "Ignored: no animation (MSL Types.Defaults.BodyColor)";
      input Real specularCoefficient = world.defaultSpecularCoefficient "Ignored: no animation";
      Real r_0[3](start = {0, 0, 0}, each unit = "m") "Position vector from origin of world frame to origin of frame_a";
      Real v_0[3](start = {0, 0, 0}, each unit = "m/s") "Absolute velocity of frame_a, resolved in world frame (= der(r_0))";
      Real a_0[3](start = {0, 0, 0}, each unit = "m/s2") "Absolute acceleration of frame_a resolved in world frame (= der(v_0))";
      parameter Boolean angles_fixed = false "= true, if angles_start are used as initial values, else as guess values";
      parameter Real angles_start[3](each unit = "rad") = {0, 0, 0} "Initial values of angles to rotate world frame around 'sequence_start' axes into frame_a";
      parameter Integer sequence_start[3] = {1, 2, 3} "Sequence of rotations to rotate world frame into frame_a at initial time";
      parameter Boolean w_0_fixed = false "= true, if w_0_start are used as initial values, else as guess values";
      parameter Real w_0_start[3](each unit = "rad/s") = {0, 0, 0} "Initial or guess values of angular velocity of frame_a resolved in world frame";
      parameter Boolean z_0_fixed = false "Not supported: must be false";
      parameter Real z_0_start[3](each unit = "rad/s2") = {0, 0, 0} "Initial values of angular acceleration z_0 = der(w_0) (unused: z_0_fixed unsupported)";
      parameter Boolean enforceStates = false "State-selection hint; ignored (this library chooses its own states)";
      parameter Boolean useQuaternions = true "State-selection hint; ignored (this library uses quaternions)";
      parameter Integer sequence_angleStates[3] = {1, 2, 3} "State-selection hint; ignored";
      final parameter Real mo(min = 0, unit = "kg") = density * length * width * height "Mass of box without hole";
      final parameter Real mi(min = 0, unit = "kg") = density * length * innerWidth * innerHeight "Mass of hole of box";
      final parameter Real m(min = 0, unit = "kg") = mo - mi "Mass of box";
      final parameter Frames.Orientation R = Frames.Orientation(T = Frames.from_nxyT(r, widthDirection), w = zeros(3)) "Orientation object from frame_a to coordinates system spanned by r and widthDirection";
      final parameter Real r_CM[3](each unit = "m") = r_shape + Modelica.Math.Vectors.normalizeWithAssert(lengthDirection) * length / 2 "Position vector from origin of frame_a to center of mass, resolved in frame_a";
      final parameter Real I[3, 3](each unit = "kg.m2") = transpose(R.T) * diagonal({mo * (width * width + height * height) - mi * (innerWidth * innerWidth + innerHeight * innerHeight), mo * (length * length + height * height) - mi * (length * length + innerHeight * innerHeight), mo * (length * length + width * width) - mi * (length * length + innerWidth * innerWidth)} / 12) * R.T "Inertia tensor of body box with respect to center of mass, parallel to frame_a (MSL Frames.resolveDyade1)";
      Body body(animation = false, r_CM = r_CM, m = m, I_11 = I[1, 1], I_22 = I[2, 2], I_33 = I[3, 3], I_21 = I[2, 1], I_31 = I[3, 1], I_32 = I[3, 2], angles_fixed = angles_fixed, angles_start = angles_start, sequence_start = sequence_start, w_0_fixed = w_0_fixed, w_0_start = w_0_start);
      FixedTranslation frameTranslation(r = r, animation = animation);
    equation
      assert(innerWidth <= width, "parameter innerWidth is greater than parameter width");
      assert(innerHeight <= height, "parameter innerHeight is greater than parameter height");
      assert(not z_0_fixed, "BodyBox: z_0_fixed = true is not supported");
      r_0 = frame_a.r_0;
      v_0 = body.v_0;
      a_0 = body.a_0;
      connect(frame_a, frameTranslation.frame_a);
      connect(frame_b, frameTranslation.frame_b);
      connect(frame_a, body.frame_a);
    end BodyBox;

    model BodyCylinder "Rigid body with cylinder shape; mass and inertia from cylinder data and density (MSL names)"
      // MSL Parts.BodyCylinder: a FixedTranslation r from frame_a to frame_b plus a Body at frame_a, with
      // m = density pi length (radius^2 - innerRadius^2), r_CM = r_shape + normalize(lengthDirection) length/2 and
      // I = resolveDyade1(from_nxy(r, {0,1,0}), diag({(mo radius^2 - mi innerRadius^2)/2, I22, I22})), all with MSL's formulas.
      outer MultiBodyLie.World world;
      Interfaces.Frame_a frame_a;
      Interfaces.Frame_b frame_b;
      parameter Boolean animation = true "Ignored: no animation";
      parameter Real r[3](start = {0.1, 0, 0}, each unit = "m") "Vector from frame_a to frame_b resolved in frame_a";
      parameter Real r_shape[3](each unit = "m") = {0, 0, 0} "Vector from frame_a to cylinder origin, resolved in frame_a";
      parameter Real lengthDirection[3] = Modelica.Units.Conversions.to_unit1(r - r_shape) "Vector in length direction of cylinder, resolved in frame_a";
      parameter Real length(unit = "m") = Modelica.Math.Vectors.length(r - r_shape) "Length of cylinder";
      parameter Real diameter(unit = "m") = length / world.defaultWidthFraction "Diameter of cylinder";
      parameter Real innerDiameter(unit = "m") = 0 "Inner diameter of cylinder (0 <= innerDiameter <= Diameter)";
      parameter Real density(unit = "kg/m3") = 7700 "Density of cylinder [kg/m3]";
      input Integer color[3] = {0, 128, 255} "Ignored: no animation (MSL Types.Defaults.BodyColor)";
      input Real specularCoefficient = world.defaultSpecularCoefficient "Ignored: no animation";
      Real r_0[3](start = {0, 0, 0}, each unit = "m") "Position vector from origin of world frame to origin of frame_a";
      Real v_0[3](start = {0, 0, 0}, each unit = "m/s") "Absolute velocity of frame_a, resolved in world frame (= der(r_0))";
      Real a_0[3](start = {0, 0, 0}, each unit = "m/s2") "Absolute acceleration of frame_a resolved in world frame (= der(v_0))";
      parameter Boolean angles_fixed = false "= true, if angles_start are used as initial values, else as guess values";
      parameter Real angles_start[3](each unit = "rad") = {0, 0, 0} "Initial values of angles to rotate world frame around 'sequence_start' axes into frame_a";
      parameter Integer sequence_start[3] = {1, 2, 3} "Sequence of rotations to rotate world frame into frame_a at initial time";
      parameter Boolean w_0_fixed = false "= true, if w_0_start are used as initial values, else as guess values";
      parameter Real w_0_start[3](each unit = "rad/s") = {0, 0, 0} "Initial or guess values of angular velocity of frame_a resolved in world frame";
      parameter Boolean z_0_fixed = false "Not supported: must be false";
      parameter Real z_0_start[3](each unit = "rad/s2") = {0, 0, 0} "Initial values of angular acceleration z_0 = der(w_0) (unused: z_0_fixed unsupported)";
      parameter Boolean enforceStates = false "State-selection hint; ignored (this library chooses its own states)";
      parameter Boolean useQuaternions = true "State-selection hint; ignored (this library uses quaternions)";
      parameter Integer sequence_angleStates[3] = {1, 2, 3} "State-selection hint; ignored";
      final parameter Real radius(unit = "m") = diameter / 2 "Radius of cylinder";
      final parameter Real innerRadius(unit = "m") = innerDiameter / 2 "Inner-Radius of cylinder";
      final parameter Real mo(min = 0, unit = "kg") = density * Modelica.Constants.pi * length * radius * radius "Mass of cylinder without hole";
      final parameter Real mi(min = 0, unit = "kg") = density * Modelica.Constants.pi * length * innerRadius * innerRadius "Mass of hole of cylinder";
      final parameter Real I22(unit = "kg.m2") = (mo * (length * length + 3 * radius * radius) - mi * (length * length + 3 * innerRadius * innerRadius)) / 12 "Inertia with respect to axis through center of mass, perpendicular to cylinder axis";
      final parameter Real m(min = 0, unit = "kg") = mo - mi "Mass of cylinder";
      final parameter Frames.Orientation R = Frames.Orientation(T = Frames.from_nxyT(r, {0, 1, 0}), w = zeros(3)) "Orientation object from frame_a to frame spanned by cylinder axis and axis perpendicular to cylinder axis";
      final parameter Real r_CM[3](each unit = "m") = r_shape + Modelica.Math.Vectors.normalizeWithAssert(lengthDirection) * length / 2 "Position vector from origin of frame_a to center of mass, resolved in frame_a";
      final parameter Real I[3, 3](each unit = "kg.m2") = transpose(R.T) * diagonal({(mo * radius * radius - mi * innerRadius * innerRadius) / 2, I22, I22}) * R.T "Inertia tensor of cylinder with respect to center of mass, resolved in frame parallel to frame_a (MSL Frames.resolveDyade1)";
      Body body(animation = false, r_CM = r_CM, m = m, I_11 = I[1, 1], I_22 = I[2, 2], I_33 = I[3, 3], I_21 = I[2, 1], I_31 = I[3, 1], I_32 = I[3, 2], angles_fixed = angles_fixed, angles_start = angles_start, sequence_start = sequence_start, w_0_fixed = w_0_fixed, w_0_start = w_0_start);
      FixedTranslation frameTranslation(r = r, animation = animation);
    equation
      assert(innerDiameter < diameter, "parameter innerDiameter is greater than parameter diameter");
      assert(not z_0_fixed, "BodyCylinder: z_0_fixed = true is not supported");
      r_0 = frame_a.r_0;
      v_0 = body.v_0;
      a_0 = body.a_0;
      connect(frame_a, frameTranslation.frame_a);
      connect(frame_b, frameTranslation.frame_b);
      connect(frame_a, body.frame_a);
    end BodyCylinder;
    annotation(Documentation(info="<html>
<p>Choose
<a href=\"modelica://Rumoca.MultiBodyLie.Parts.FixedTranslation\">FixedTranslation</a>
for a rigid offset with no change of orientation. Use
<a href=\"modelica://Rumoca.MultiBodyLie.Parts.BodyShape\">BodyShape</a> when the two
frames also carry a mass and inertia. Keep the centre of mass distinct from the second
attachment point.</p>
</html>"));
  end Parts;

  package Joints
    partial model PartialServoJoint "Servo joint connector and coordinate interface"
      Modelica.Mechanics.Rotational.Interfaces.Flange_a axis "Always present; unconnected means tau = 0 (useAxisFlange kept for MSL compatibility)";
      Modelica.Mechanics.Rotational.Interfaces.Flange_b support "Joint housing on frame_a: angle 0; its reaction is internal to the joint torque";
      Interfaces.Frame_a frame_a;
      Interfaces.Frame_b frame_b;
      parameter Boolean useAxisFlange = false;
      parameter Boolean animation = true "Ignored: no animation";
      parameter Real n[3] = {0, 0, 1};
      parameter Real armature(min = 0, unit = "kg.m2") = 0
        "Reflected rotor inertia about the joint coordinate";
      parameter StateSelect stateSelect = StateSelect.prefer;
      final parameter Real e[3] = Modelica.Math.Vectors.normalizeWithAssert(n) "Unit vector in direction of rotation axis, resolved in frame_a (MSL: asserts length(n) > 0)";
      Real phi(start = 0, stateSelect = stateSelect, unit = "rad") "Rotation of frame_b relative to frame_a about e";
      Real w(start = 0, stateSelect = stateSelect, unit = "rad/s");
      Real a(unit = "rad/s2") "= der(w)";
      Real tau(unit="N.m") "Net shaft torque after accelerating the reflected rotor";
    end PartialServoJoint;

    model Revolute "Revolute joint about n, optionally driven through its axis flange; either direction (MSL names)"
      extends PartialServoJoint;
    protected
      // Pure rotation: X = diag(E, E) (frame_b <- frame_a), applied blockwise; X' S X by Math.rotateInertia.
      Real E[3, 3] = transpose(Math.axisRotation(e, phi)) "frame_b <- frame_a";
      Real S[6] "Motion subspace in child coordinates";
      Real IAc[21];
      Real pAc[6];
      Real Vc[6];
      Real ap[6];
      Real c[6];
      Real U[6];
      Real D;
      Real u;
      Real Ia[21];
      Real pa[6];
    initial equation
      assert(armature >= 0, "Revolute armature must be nonnegative");
    equation
      Connections.branch(frame_a.R, frame_b.R);
      axis.phi = phi;
      support.phi = 0;
      tau = axis.tau - armature * a "Net shaft torque after accelerating the reflected rotor";
      w = der(phi);
      a = der(w);
      if Connections.rooted(frame_a.R) then
        S = cat(1, e, zeros(3));
        frame_b.r_0 = frame_a.r_0;
        frame_b.R.T = E * frame_a.R.T;
        frame_b.R.w = E * frame_a.R.w + e * w;
        frame_b.v = E * frame_a.v;
        Vc = cat(1, frame_b.R.w, frame_b.v);
        IAc = -frame_b.IA;
        pAc = -frame_b.pA;
        ap = cat(1, E * frame_a.a[1:3], E * frame_a.a[4:6]);
        frame_b.a = ap + c + S * a;
        frame_b.dI = zeros(21);
        frame_a.IA = Math.rotateInertia(Ia, E);
        frame_a.pA = cat(1, transpose(E) * pa[1:3], transpose(E) * pa[4:6]);
        cat(1, frame_a.t, frame_a.f) = Rumoca.LinearAlgebra.SymmetricMatrix.unpack(6, frame_a.IA) * frame_a.a + frame_a.pA;
        frame_a.dv = zeros(3);
      else
        S = cat(1, -e, zeros(3));
        frame_a.r_0 = frame_b.r_0;
        frame_a.R.T = transpose(E) * frame_b.R.T;
        frame_a.R.w = transpose(E) * frame_b.R.w - e * w;
        frame_a.v = transpose(E) * frame_b.v;
        Vc = cat(1, frame_a.R.w, frame_a.v);
        IAc = -frame_a.IA;
        pAc = -frame_a.pA;
        ap = cat(1, transpose(E) * frame_b.a[1:3], transpose(E) * frame_b.a[4:6]);
        frame_a.a = ap + c + S * a;
        frame_a.dI = zeros(21);
        frame_b.IA = Math.rotateInertia(Ia, transpose(E));
        frame_b.pA = cat(1, E * pa[1:3], E * pa[4:6]);
        cat(1, frame_b.t, frame_b.f) = Rumoca.LinearAlgebra.SymmetricMatrix.unpack(6, frame_b.IA) * frame_b.a + frame_b.pA;
        frame_b.dv = zeros(3);
      end if;
      c = cat(1, cross(Vc[1:3], S[1:3] * w), cross(Vc[4:6], S[1:3] * w)) "crm(Vc) (S w) with S = {+-e, 0}";
      // Articulated-body step (package header): solve this joint's acceleration and eliminate it from the parent's view.
      U = Symmetric.mulVec(IAc,S);
      D = S * U + armature;
      u = axis.tau - S * pAc;
      Ia = IAc - Symmetric.outerProduct(U) / D;
      pa = pAc + Symmetric.mulVec(Ia,c) + U * (u / D);
      a = (u - U * (ap + c)) / D;
      annotation(Documentation(info = "<html>
<p>The axis flange supplies commanded generalized torque. The reported
<code>tau</code> is the net shaft torque transferred to the bodies after the
relative rotor inertia has been accelerated. With zero armature this is the
original joint.</p>
<p>A nonnegative armature J stores J*w*w/2. Its torque is J*a, so axis torque
minus shaft torque, multiplied by w, equals the rotor energy derivative.
The articulated-body elimination includes J directly in S*IA*S+J; it does
not close an acceleration-feedback loop through an external rotor.</p>
<p>When migrating an external reflected-inertia drive, move its J to this
parameter and supply the same command torque at axis. Remove the external
inertia to avoid counting it twice. Frame wrenches and net shaft torque retain
their meaning; the actuator-side flange is now on the command side of the
rotor. Both connection-root directions use the same relative coordinate.</p>
</html>"));
    end Revolute;

    model Prismatic "Prismatic joint along n, optionally driven through its axis flange; either direction (MSL names)"
      // MSL Joints.Prismatic: frame_b.r_0 = frame_a.r_0 + resolve1(frame_a.R, e s), frame_b.R = frame_a.R, f = -e frame_b.f.
      // Articulated form as Revolute, with the motion subspace S = {0; e} and the pure translation X = motionTransform(I, e s)
      // (X a = {a1, a2 - r x a1}, X' p = {p1 + r x p2, p2}, X' S X by Math.translateInertia, as FixedTranslation).
      outer MultiBodyLie.World world;
      Modelica.Mechanics.Translational.Interfaces.Flange_a axis "Always present; unconnected means f = 0 (useAxisFlange kept for MSL compatibility)";
      Modelica.Mechanics.Translational.Interfaces.Flange_b support "Drive support, assumed fixed in the world frame (NOT in the joint), as MSL: s = 0; its reaction does not enter frame_a or frame_b";
      Interfaces.Frame_a frame_a;
      Interfaces.Frame_b frame_b;
      parameter Boolean useAxisFlange = false;
      parameter Boolean animation = true "Ignored: no animation";
      parameter Real n[3] = {1, 0, 0} "Axis of translation resolved in frame_a (= same as in frame_b)";
      parameter Real boxWidthDirection[3] = {0, 1, 0} "Ignored: no animation";
      parameter Real boxWidth(unit = "m") = world.defaultJointWidth "Ignored: no animation";
      parameter Real boxHeight(unit = "m") = boxWidth "Ignored: no animation";
      input Integer boxColor[3] = {255, 0, 0} "Ignored: no animation (MSL Types.Defaults.JointColor)";
      input Real specularCoefficient = world.defaultSpecularCoefficient "Ignored: no animation";
      parameter StateSelect stateSelect = StateSelect.prefer;
      final parameter Real e[3] = Modelica.Math.Vectors.normalizeWithAssert(n) "Unit vector in direction of prismatic axis n (MSL: asserts length(n) > 0)";
      Real s(start = 0, final stateSelect = stateSelect, unit = "m") "Relative distance between frame_a and frame_b";
      Real v(start = 0, final stateSelect = stateSelect, unit = "m/s") "First derivative of s (relative velocity)";
      Real a(start = 0, unit = "m/s2") "Second derivative of s (relative acceleration)";
      Real f(unit = "N") "Actuation force in direction of joint axis";
    protected
      Real r[3] "Translation from the parent frame's origin to the child's, parent (= child) coordinates";
      Real S[6] "Motion subspace in child coordinates";
      Real IAc[21];
      Real pAc[6];
      Real Vc[6];
      Real ap[6];
      Real c[6];
      Real U[6];
      Real D;
      Real u;
      Real Ia[21];
      Real pa[6];
    equation
      Connections.branch(frame_a.R, frame_b.R);
      axis.s = s;
      support.s = 0;
      f = axis.f;
      v = der(s);
      a = der(v);
      if Connections.rooted(frame_a.R) then
        S = cat(1, zeros(3), e);
        r = e * s;
        frame_b.r_0 = frame_a.r_0 + transpose(frame_a.R.T) * r;
        frame_b.R.T = frame_a.R.T;
        frame_b.R.w = frame_a.R.w;
        frame_b.v = frame_a.v + cross(frame_a.R.w, r) + e * v;
        Vc = cat(1, frame_b.R.w, frame_b.v);
        IAc = -frame_b.IA;
        pAc = -frame_b.pA;
        ap = cat(1, frame_a.a[1:3], frame_a.a[4:6] - cross(r, frame_a.a[1:3]));
        frame_b.a = ap + c + S * a;
        frame_b.dI = zeros(21);
        frame_a.IA = Math.translateInertia(Ia, r);
        frame_a.pA = cat(1, pa[1:3] + cross(r, pa[4:6]), pa[4:6]);
        cat(1, frame_a.t, frame_a.f) = Rumoca.LinearAlgebra.SymmetricMatrix.unpack(6, frame_a.IA) * frame_a.a + frame_a.pA;
        frame_a.dv = zeros(3);
      else
        S = cat(1, zeros(3), -e);
        r = -e * s;
        frame_a.r_0 = frame_b.r_0 + transpose(frame_b.R.T) * r;
        frame_a.R.T = frame_b.R.T;
        frame_a.R.w = frame_b.R.w;
        frame_a.v = frame_b.v + cross(frame_b.R.w, r) - e * v;
        Vc = cat(1, frame_a.R.w, frame_a.v);
        IAc = -frame_a.IA;
        pAc = -frame_a.pA;
        ap = cat(1, frame_b.a[1:3], frame_b.a[4:6] - cross(r, frame_b.a[1:3]));
        frame_a.a = ap + c + S * a;
        frame_a.dI = zeros(21);
        frame_b.IA = Math.translateInertia(Ia, r);
        frame_b.pA = cat(1, pa[1:3] + cross(r, pa[4:6]), pa[4:6]);
        cat(1, frame_b.t, frame_b.f) = Rumoca.LinearAlgebra.SymmetricMatrix.unpack(6, frame_b.IA) * frame_b.a + frame_b.pA;
        frame_b.dv = zeros(3);
      end if;
      c = cat(1, zeros(3), cross(Vc[1:3], S[4:6] * v)) "crm(Vc) (S v) with S = {0, +-e}";
      U = Symmetric.mulVec(IAc,S);
      D = S * U;
      u = f - S * pAc;
      Ia = IAc - Symmetric.outerProduct(U) / D;
      pa = pAc + Symmetric.mulVec(Ia,c) + U * (u / D);
      a = (u - U * (ap + c)) / D;
    end Prismatic;
    annotation(Documentation(info="<html>
<p>A <a href=\"modelica://Rumoca.MultiBodyLie.Joints.Revolute\">Revolute</a> joint turns
about its axis in radians. A
<a href=\"modelica://Rumoca.MultiBodyLie.Joints.Prismatic\">Prismatic</a> joint moves
along the axis in metres. Choose a nonzero axis and check its direction before
comparing positive motion with a measured displacement.</p>
</html>"));
  end Joints;

  package Forces
    package Internal "Functions used by the gravity field of World"
      function standardGravityAcceleration "Uniform or point gravity field (MSL name and formula)"
        extends Interfaces.partialGravityAcceleration;
        input Types.GravityTypes gravityType "Type of gravity field";
        input Real g[3](each unit = "m/s2") "Constant gravity acceleration, world (UniformGravity)";
        input Real mu(unit = "m3/s2") "Field constant (PointGravity)";
      algorithm
        gravity := if gravityType == Types.GravityTypes.UniformGravity then g
                   else if gravityType == Types.GravityTypes.PointGravity then -(mu / (r * r)) * (r / sqrt(r * r))
                   else zeros(3);
      end standardGravityAcceleration;
      annotation(Documentation(info="<html>
<p>The gravity helper selects a constant vector, a central inverse-square field or zero
acceleration. The point field uses distance from the world origin. Keep the evaluation
point away from the origin where this acceleration is undefined.</p>
</html>"));
    end Internal;

    model WorldForce "External force acting at frame_b (MSL names; resolveInFrame world or frame_b)"
      Modelica.Blocks.Interfaces.RealInput force[3];
      Interfaces.Frame_b frame_b;
      parameter Types.ResolveInFrameB resolveInFrame = Types.ResolveInFrameB.world;
      parameter Boolean animation = true "Ignored: no animation";
    equation
      frame_b.f = -(if resolveInFrame == Types.ResolveInFrameB.world then frame_b.R.T * force else force);
      frame_b.t = zeros(3);
      frame_b.pA = cat(1, frame_b.t, frame_b.f);
      frame_b.IA = zeros(21);
      frame_b.dv = zeros(3);
    end WorldForce;

    model WorldForceAndTorque "External force and torque acting at frame_b (MSL names; resolveInFrame world or frame_b)"
      Modelica.Blocks.Interfaces.RealInput force[3];
      Modelica.Blocks.Interfaces.RealInput torque[3];
      Interfaces.Frame_b frame_b;
      parameter Types.ResolveInFrameB resolveInFrame = Types.ResolveInFrameB.world;
      parameter Boolean animation = true "Ignored: no animation";
    equation
      frame_b.f = -(if resolveInFrame == Types.ResolveInFrameB.world then frame_b.R.T * force else force);
      frame_b.t = -(if resolveInFrame == Types.ResolveInFrameB.world then frame_b.R.T * torque else torque);
      frame_b.pA = cat(1, frame_b.t, frame_b.f);
      frame_b.IA = zeros(21);
      frame_b.dv = zeros(3);
    end WorldForceAndTorque;

    model Spring "Linear translational spring with optional point mass on the connection line (MSL names)"
      // MSL Forces.Spring = Translational.Components.Spring inside LineForceWithMass (LineForceBase), as one force element.
      // Kinematics as LineForceBase: length = |r_rel_0|, s = max(length, s_small) only guards the direction e = r_rel_0/s,
      // and length > s_small is asserted. Spring law on the actual length: f = c (length - s_unstretched).
      // Point forces at both origins, no torques. MSL: frame_a.f = resolve2(R_a, m (1-h) ag_CM - e fa),
      // frame_b.f = resolve2(R_b, m h ag_CM - e fb), where MSL's flange connection gives fa = f, fb = -f, and
      // ag_CM = (1-h) a_a + h a_b - g(r_CM) (h = lengthFraction). For m = 0 MSL's massless branch applies: no CM kinematics
      // and no gravity evaluation. Written in this library's form: each frame's cut wrench is IA a + pA, with the frame's
      // own acceleration term as a point mass at its origin (IA) and the rest in pA.
      outer MultiBodyLie.World world;
      Interfaces.Frame_a frame_a;
      Interfaces.Frame_b frame_b;
      parameter Boolean animation = true "Ignored: no animation";
      parameter Boolean showMass = true "Ignored: no animation";
      parameter Real c(final min = 0, unit = "N/m") "Spring constant [N/m]";
      parameter Real s_unstretched(unit = "m") = 0 "Unstretched spring length [m]";
      parameter Real m(min = 0, unit = "kg") = 0 "Spring mass on the connection line [kg]";
      parameter Real lengthFraction(min = 0, max = 1) = 0.5 "Mass location from frame_a as a fraction of the distance a -> b";
      input Real width(unit = "m") = world.defaultForceWidth "Ignored: no animation (width of spring)";
      input Real coilWidth(unit = "m") = width / 10 "Ignored: no animation (width of spring coil)";
      parameter Integer numberOfWindings = 5 "Ignored: no animation";
      input Integer color[3] = {0, 0, 255} "Ignored: no animation (MSL Types.Defaults.SpringColor)";
      input Real specularCoefficient = world.defaultSpecularCoefficient "Ignored: no animation";
      input Real massDiameter(unit = "m") = max(0, (width - 2 * coilWidth) * 0.9) "Ignored: no animation (diameter of mass point sphere)";
      input Integer massColor[3] = {0, 128, 255} "Ignored: no animation (MSL Types.Defaults.BodyColor)";
      parameter Real s_small(unit = "m") = 1e-10 "Prevent zero-division if distance between frame_a and frame_b is zero";
      parameter Boolean fixedRotationAtFrame_a = false "Not supported: must be false";
      parameter Boolean fixedRotationAtFrame_b = false "Not supported: must be false";
      Real r_rel_a[3](each unit = "m") "Position vector from origin of frame_a to origin of frame_b, resolved in frame_a";
      Real e_a[3] "Unit vector from frame_a to frame_b, resolved in frame_a";
      Real f(unit = "N") "Line force (positive, if acting on frame_b and directed from frame_a to frame_b)";
      Real length(unit = "m") "Distance between the origin of frame_a and the origin of frame_b";
      Real s(unit = "m") "(Guarded) distance between the origins (>= s_small)";
      Real r_rel_0[3](each unit = "m") "Position vector from frame_a to frame_b, world";
      Real e_rel_0[3] "Unit vector from frame_a to frame_b, world";
    protected
      final parameter Real ma = m * (1 - lengthFraction) "Line mass share carried by frame_a";
      final parameter Real mb = m * lengthFraction "Line mass share carried by frame_b";
      Real acc_a[3] "Origin acceleration of frame_a, world";
      Real acc_b[3] "Origin acceleration of frame_b, world";
      // Gravity in a binding, as in Body (an equation-section call read the World class default instead of the inner
      // modifier under rumoca b3afe4cb). Not evaluated at m = 0, as MSL's massless branch.
      Real g_CM[3] = if m > 0 then world.gravityAcceleration(frame_a.r_0 + lengthFraction * r_rel_0) else zeros(3) "Gravity at the line mass, world";
    equation
      assert(not fixedRotationAtFrame_a and not fixedRotationAtFrame_b, "Spring: fixedRotationAtFrame_a/b is not supported");
      assert(noEvent(length > s_small), "
The distance between the origin of frame_a and the origin of frame_b
of a line force component became smaller as parameter s_small
(= a small number, defined in the \"Advanced\" menu). The distance is
set to s_small, although it is smaller, to avoid a division by zero
when computing the direction of the line force. Possible reasons
for this situation:
- At initial time the distance may already be zero: Change the initial
  positions of the bodies connected by this element.
- Hardware stops are not modeled or are modeled not stiff enough.
  Include stops, e.g., stiff springs, or increase the stiffness
  if already present.
- Another error in your model may lead to unrealistically large forces
  and torques that would in reality destroy the stops.
- The flange_b connector might be defined by a pre-defined motion,
  e.g., with Modelica.Mechanics.Translational.Position and the
  predefined flange_b.s is zero or negative.
");
      r_rel_0 = frame_b.r_0 - frame_a.r_0;
      length = sqrt(r_rel_0 * r_rel_0);
      s = noEvent(max(length, s_small));
      e_rel_0 = r_rel_0 / s;
      r_rel_a = Frames.resolve2(frame_a.R, r_rel_0);
      e_a = r_rel_a / s;
      f = c * (length - s_unstretched);
      if m > 0 then
        acc_a = transpose(frame_a.R.T) * (frame_a.a[4:6] + cross(frame_a.R.w, frame_a.v));
        acc_b = transpose(frame_b.R.T) * (frame_b.a[4:6] + cross(frame_b.R.w, frame_b.v));
        // frame_a: m(1-h)((1-h) a_a + h a_b - g) - e f; frame_b: m h((1-h) a_a + h a_b - g) + e f.
        frame_a.IA = Rumoca.LinearAlgebra.SymmetricMatrix.pack(Math.spatialInertia(ma * (1 - lengthFraction), zeros(3), zeros(3, 3)));
        frame_a.pA = cat(1, zeros(3), ma * (1 - lengthFraction) * cross(frame_a.R.w, frame_a.v)
          + frame_a.R.T * (ma * lengthFraction * acc_b - ma * g_CM - e_rel_0 * f));
        frame_b.IA = Rumoca.LinearAlgebra.SymmetricMatrix.pack(Math.spatialInertia(mb * lengthFraction, zeros(3), zeros(3, 3)));
        frame_b.pA = cat(1, zeros(3), mb * lengthFraction * cross(frame_b.R.w, frame_b.v)
          + frame_b.R.T * (mb * (1 - lengthFraction) * acc_a - mb * g_CM + e_rel_0 * f));
      else
        // MSL massless branch: frame_a.f = -resolve2(R_a, e fa), frame_b.f = -resolve2(R_b, e fb).
        acc_a = zeros(3);
        acc_b = zeros(3);
        frame_a.IA = zeros(21);
        frame_a.pA = cat(1, zeros(3), -(frame_a.R.T * (e_rel_0 * f)));
        frame_b.IA = zeros(21);
        frame_b.pA = cat(1, zeros(3), frame_b.R.T * (e_rel_0 * f));
      end if;
      cat(1, frame_a.t, frame_a.f) = Rumoca.LinearAlgebra.SymmetricMatrix.unpack(6, frame_a.IA) * frame_a.a + frame_a.pA;
      cat(1, frame_b.t, frame_b.f) = Rumoca.LinearAlgebra.SymmetricMatrix.unpack(6, frame_b.IA) * frame_b.a + frame_b.pA;
      frame_a.dv = zeros(3);
      frame_b.dv = zeros(3);
    end Spring;
    function tensionOnlyLine "Damped tension in the axis between a moving point and its anchor"
      input Real lead[3](each unit="m") "Anchor to attachment, world frame";
      input Real velocity[3](each unit="m/s") "Attachment relative to anchor, world frame";
      input Real freeLength(unit="m"),stiffness(unit="N/m"),damping(unit="N.s/m");
      output Real force[3](each unit="N") "Force on the attachment, world frame";
      output Real tension(unit="N");
    protected
      Real distance(unit="m"),axis[3];
    algorithm
      distance:=sqrt(lead*lead);
      axis:=lead/max(.001,distance);
      tension:=if distance>freeLength then max(0,stiffness*(distance-freeLength)+damping*(velocity*axis)) else 0;
      force:=-tension*axis;
    end tensionOnlyLine;
    annotation(Documentation(info="<html>
<a href=\"modelica://Rumoca.MultiBodyLie.Forces.WorldForce\">WorldForce</a> applies a force in newtons at the connected origin. Use <a href=\"modelica://Rumoca.MultiBodyLie.Forces.WorldForceAndTorque\">WorldForceAndTorque</a> to add a moment in newton metres. Both take world components by default. Choose <code>frame_b</code> for a load whose coordinates move with the body.
</html>"));
  end Forces;

  annotation(preferredView="info", Documentation(info="<html>
<p>MultiBodyLie models rigid mechanisms with familiar bodies, joints and
frames. It makes the mechanical structure explicit in Modelica equations,
so models can compose mechanical, electrical and control components and
the compiler can inspect the equations it generates code from.</p>

<h4>Efficient articulated dynamics</h4>
<p>Each <a href=\"modelica://Rumoca.MultiBodyLie.Interfaces.Frame\">frame</a>
carries its subtree's articulated inertia and bias wrench. Joints eliminate
their local accelerations as the contributions travel toward the root, then
recover those accelerations on the outward pass. This gives an unconstrained
tree linear work in the number of bodies for bounded joint dimensions.
<a href=\"modelica://Rumoca.MultiBodyLie.ArticulatedBody\">ArticulatedBody</a>
provides calls for floating trees with scalar or multi-axis joints and
externally applied body wrenches. Revolute joints can include reflected
rotor inertia, and actuator effort can depend on an electrical model.
<a href=\"modelica://RumPakStd.Entities.Microduck.Robot\">MicroDuck</a>
connects its servos to a shared battery so voltage changes can affect all
the actuators.</p>

<h4>Reusable and checked inertia solves</h4>
<p><a href=\"modelica://Rumoca.LinearAlgebra.Sparse.TreeLDL\">TreeLDL</a>
stores only the symmetric entries allowed by the tree and factors them
once per configuration. The same factor serves multiple effort and
constraint queries. Principal mass properties can be checked during
model preparation, and scaled factors can reject unreliable pivots at
the selected arithmetic precision.
<a href=\"modelica://Rumoca.MultiBodyLie.TreeConstraints\">TreeConstraints</a>
uses the factored inertia for independent loop-closure rows and elliptic
frictional impacts. The open-tree sweep and constraint solve are distinct
operations, so a mechanism can choose the contact or closure law it needs.</p>

<h4>Why use Lie groups for a moving body?</h4>
<p>Imagine asking a robot to turn one degree around its own up axis.
The <a href=\"modelica://Rumoca.MultiBodyLie.Integration.bodyAngularStep\">rotation
update</a> applies that small turn to the orientation the robot already has.
Composing two rotations gives another valid rotation.</p>
<p>The same idea makes derivatives simpler. An orientation is stored as a
four-number quaternion. A small physical turn needs only three numbers,
one for each body axis. Add three small translations and there are six
ways to perturb the pose of a floating body.
<a href=\"modelica://Rumoca.MultiBodyLie.FloatingStepSensitivity\">FloatingStepSensitivity</a>
uses those six directions to predict how a change affects the next pose
and to trace a gradient backward through the step.</p>
<p>Now imagine a body spinning freely with no external torque. As the
body turns, the components of its angular momentum in its own axes may
change. Measured in fixed world axes, its angular momentum should stay
constant. The <a href=\"modelica://Rumoca.MultiBodyLie.FreeRigidBody.variationalStep\">variational
step</a> uses the same turn to update the orientation and to express
momentum in the body's new axes. This preserves world angular momentum
in exact arithmetic. The step reports when its rotation solve fails.</p>
</html>"));
end MultiBodyLie;
