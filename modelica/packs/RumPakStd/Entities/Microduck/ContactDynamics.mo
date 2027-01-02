// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Microduck;
package ContactDynamics "Articulated physics driven by contact points and loads supplied by a scene"
  import A = RumPakStd.Entities.Microduck.ArticulatedMechanics;
  import Contact = Rumoca.Collision.PyramidalContact;
  import Solver = Rumoca.Collision.UnilateralSolver;
  import MeshPlane = Rumoca.Collision.MeshPlane;
  import Inertia = Rumoca.LinearAlgebra.Sparse.TreeLDL;
  import Integration = Rumoca.MultiBodyLie.Integration;

  partial function ContactSolve "Resolve the assembled contacts on the rigid tree"
    input Real point[:,3] "Contact locations in world coordinates";
    input Real normal[size(point,1),3] "Unit normals pointing from the surface toward the robot";
    input Real gap[size(point,1)] "Signed contact distances, negative on penetration";
    input Integer body[size(point,1)] "One-based robot body owning each contact";
    input Integer contactCount "Number of active entries at the start of the arrays";
    input Real step(unit="s");
    input Real frictionCoefficient;
    input Real bodyInverseWeight[A.bodies];
    input Real jointDryFriction[A.dofs];
    input Real jointInverseWeight[A.dofs];
    input Boolean useJointLimits;
    input Real hingePosition[A.hinges];
    input Real bodyPosition[A.bodies,3];
    input Real bodyRotation[A.bodies,3,3];
    input Real jointAxis[A.hinges,3];
    input Real velocity[A.dofs];
    input Real mass[A.dofs,A.dofs];
    input Real freeAcceleration[A.dofs];
    input Real warmAcceleration[A.dofs];
    output Real acceleration[A.dofs];
    output Real soleForce[2];
    output Boolean converged;
    output Real constraintEffort[A.dofs] "Generalized force from the solved constraint rows";
  end ContactSolve;

  function solve "Resolve contact, joint friction and end stops in one coupled system"
    extends ContactSolve;
  algorithm
    (acceleration,soleForce,converged,constraintEffort) := solveWith(
      point,normal,gap,body,contactCount,step,frictionCoefficient,bodyInverseWeight,
      jointDryFriction,jointInverseWeight,useJointLimits,hingePosition,bodyPosition,
      bodyRotation,jointAxis,velocity,mass,freeAcceleration,warmAcceleration,function Solver.newton());
  end solve;

  function solveWith "Resolve the assembled contacts on the rigid tree using supplied solvers"
    extends ContactSolve;
    input Solver.Solve constraintSolver;
  protected
    Integer slots = size(point,1);
    Integer rows = max(48,4 * slots + A.dofs + A.hinges);
    // Slot one is the fixed world body. The native tree remains rooted at its trunk.
    constant Integer parent[A.bodies+1] = cat(1,{0},A.parent + fill(1,A.bodies));
    constant Integer firstDof[A.bodies+1] = cat(1,{0},A.firstDof);
    constant Integer dofCount[A.bodies+1] = cat(1,{0},A.dofCount);
    constant Integer joint[A.bodies+1] = cat(1,{0},A.bodyJoint);
    Real basis[slots,3,3];
    Integer pair[slots,2];
    Real jacobian[rows,A.dofs];
    Real reference[rows];
    Real diagonal[rows];
    Real frictionLimit[rows];
    Real forces[rows];
    Real first24[24];
    Real first48[48];
    Real rowCount;
    Integer rowsPerPoint;
    Integer first;
    Integer foot;
    Real vertical;
  algorithm
    assert(contactCount >= 0 and contactCount <= slots, "Invalid number of active contacts");
    soleForce := zeros(2);
    if contactCount == 0 and max(jointDryFriction) == 0 and not useJointLimits then
      acceleration := freeAcceleration;
      constraintEffort := zeros(A.dofs);
      converged := true;
      return;
    end if;
    basis := zeros(slots,3,3);
    pair := fill(1,slots,2);
    rowsPerPoint := if frictionCoefficient > 0 then 4 else 1;
    for i in 1:slots loop
      if i > contactCount then
        break;
      end if;
      assert(body[i] >= 1 and body[i] <= A.bodies, "Unknown contact body");
      pair[i,2] := body[i] + 1;
      basis[i,:,:] := MeshPlane.contactFrame(normal[i,:]);
    end for;
    (jacobian, reference, diagonal, frictionLimit, rowCount) := Contact.assemble(
      rows, parent, firstDof, dofCount, joint,
      cat(1,zeros(1,3),bodyPosition), cat(1,{identity(3)},bodyRotation),
      cat(1,{0.0},bodyInverseWeight), bodyPosition[2:A.bodies,:], jointAxis,
      velocity, jointDryFriction, jointInverseWeight, {{0.02,1} for i in 1:A.dofs},
      {{0.9,0.95,0.001,0.5,2} for i in 1:A.dofs}, contactCount, pair,
      fill(if rowsPerPoint == 4 then 3 else 1, slots),
      point, basis, {{frictionCoefficient,frictionCoefficient,0,0,0} for i in 1:slots}, gap,
      {{0.02,1} for i in 1:slots}, {{0.9,0.95,0.001,0.5,2} for i in 1:slots}, 1, step,
      limitDof=7:A.dofs, limitPosition=hingePosition,
      limitRange={{A.minimum[i],A.maximum[i]} for i in 1:A.hinges}, enableJointLimits=useJointLimits);
    forces := zeros(rows);
    // Zero rows contribute neither inertia nor force. Solve the smallest fixed
    // block that contains all witnesses and retain full capacity for a fall.
    if rowCount <= 24 then
      (acceleration, first24, converged) := constraintSolver(
        A.dofs, 24, mass, jacobian[1:24,:], diagonal[1:24], reference[1:24], freeAcceleration,
        1e-10, 24, frictionLimit[1:24], warmAcceleration, 1e-26, 1e-13);
      forces[1:24] := first24;
    elseif rowCount <= 48 then
      (acceleration, first48, converged) := constraintSolver(
        A.dofs, 48, mass, jacobian[1:48,:], diagonal[1:48], reference[1:48], freeAcceleration,
        1e-10, 24, frictionLimit[1:48], warmAcceleration, 1e-26, 1e-13);
      forces[1:48] := first48;
    else
      (acceleration, forces, converged) := constraintSolver(
        A.dofs, rows, mass, jacobian, diagonal, reference, freeAcceleration,
        1e-10, 24, frictionLimit, warmAcceleration, 1e-26, 1e-13);
    end if;
    constraintEffort := transpose(jacobian) * forces;
    first := integer(rowCount) - rowsPerPoint * contactCount + 1;
    for i in 1:slots loop
      if i > contactCount then
        break;
      end if;
      if body[i] == 6 or body[i] == 16 then
        vertical := 0;
        for offset in 0:3 loop
          if offset >= rowsPerPoint then
            break;
          end if;
          vertical := vertical + jacobian[first+offset,3] * forces[first+offset];
        end for;
        foot := if body[i] == 6 then 1 else 2;
        soleForce[foot] := soleForce[foot] + vertical;
      end if;
      first := first + rowsPerPoint;
    end for;
  end solveWith;

  function constrainedAcceleration "Evaluate the constrained dynamics at the supplied state and trial duration"
    input Real point[:,3] "Contact locations in world coordinates";
    input Real normal[size(point,1),3] "Unit normals pointing from the surface toward the robot";
    input Real gap[size(point,1)] "Signed contact distances, negative on penetration";
    input Integer body[size(point,1)] "One-based robot body owning each contact";
    input Integer contactCount "Number of active entries at the start of the arrays";
    input Real step(unit="s");
    input Real frictionCoefficient;
    input Real bodyInverseWeight[A.bodies];
    input Real jointDryFriction[A.dofs];
    input Real jointInverseWeight[A.dofs];
    input Boolean useJointLimits;
    input Real q[A.positions];
    input Real v[A.dofs];
    input Real warm[A.dofs];
    input Boolean useWarmStart;
    input Real bodyPosition[A.bodies,3];
    input Real bodyRotation[A.bodies,3,3];
    input Real jointAxis[A.hinges,3];
    input Real mass[A.dofs,A.dofs];
    input Real freeEffort[A.dofs] "Actuation plus applied world effort minus bias";
    input Boolean useSparseInertia;
    input Solver.Solve constraintSolver;
    output Real acceleration[A.dofs];
    output Real soleForce[2];
    output Boolean converged;
    output Boolean inertiaFactored;
    output Real packedMass[A.inertiaEntries];
    output Real constraintEffort[A.dofs];
  protected
    Real freeAcceleration[A.dofs];
  algorithm
    if useSparseInertia then
      packedMass := Inertia.packLower(mass,A.inertiaRowStart,A.inertiaColumn);
      (freeAcceleration,inertiaFactored) := Inertia.solve(packedMass,freeEffort,A.inertiaRowStart,A.inertiaColumn);
    else
      packedMass := zeros(A.inertiaEntries);
      inertiaFactored := false;
    end if;
    if not inertiaFactored then
      freeAcceleration := Rumoca.LinearAlgebra.SymmetricMatrix.solveDenseVector(mass,freeEffort);
    end if;
    (acceleration,soleForce,converged,constraintEffort) := solveWith(point,normal,gap,body,contactCount,step,
      frictionCoefficient,bodyInverseWeight,jointDryFriction,jointInverseWeight,useJointLimits,
      q[8:A.positions],bodyPosition,bodyRotation,jointAxis,v,mass,freeAcceleration,
      if useWarmStart then warm else freeAcceleration,constraintSolver);
  end constrainedAcceleration;

  partial function ContactAdvance "Advance the rigid tree with scene contacts"
    input Real point[:,3] "Contact locations in world coordinates";
    input Real normal[size(point,1),3] "Unit normals pointing from the surface toward the robot";
    input Real gap[size(point,1)] "Signed contact distances, negative on penetration";
    input Integer body[size(point,1)] "One-based robot body owning each contact";
    input Integer contactCount "Number of active entries at the start of the arrays";
    input Real step(unit="s");
    input Real frictionCoefficient;
    input Real bodyInverseWeight[A.bodies];
    input Real jointDryFriction[A.dofs];
    input Real jointInverseWeight[A.dofs];
    input Boolean useJointLimits;
    input Real q[A.positions];
    input Real v[A.dofs];
    input Real warm[A.dofs];
    input Boolean useWarmStart;
    input Real bodyPosition[A.bodies,3];
    input Real bodyRotation[A.bodies,3,3];
    input Real jointAxis[A.hinges,3];
    input Real mass[A.dofs,A.dofs];
    input Real damping[A.dofs];
    input Real freeEffort[A.dofs] "Actuation plus applied world effort minus bias";
    input Boolean useSparseInertia;
    output Real position[A.positions];
    output Real velocity[A.dofs];
    output Real acceleration[A.dofs];
    output Real soleForce[2];
    output Boolean converged;
  end ContactAdvance;

  function advance "Integrate one physics step using the world contacts and net unconstrained effort at its start"
    extends ContactAdvance;
  algorithm
    (position,velocity,acceleration,soleForce,converged) := advanceWith(
      point,normal,gap,body,contactCount,step,frictionCoefficient,bodyInverseWeight,
      jointDryFriction,jointInverseWeight,useJointLimits,q,v,warm,useWarmStart,bodyPosition,
      bodyRotation,jointAxis,mass,damping,freeEffort,useSparseInertia,
      function Solver.newton(),function Integration.dampedEulerVelocity());
  end advance;

  function advanceWith "Advance the rigid tree with scene contacts using supplied solvers"
    extends ContactAdvance;
    input Solver.Solve constraintSolver;
    input Integration.VelocityStep velocitySolver;
  protected
    Real packedMass[A.inertiaEntries];
    Boolean inertiaFactored;
    Real constraintEffort[A.dofs];
  algorithm
    (acceleration,soleForce,converged,inertiaFactored,packedMass,constraintEffort) := constrainedAcceleration(
      point,normal,gap,body,contactCount,step,frictionCoefficient,bodyInverseWeight,
      jointDryFriction,jointInverseWeight,useJointLimits,q,v,warm,useWarmStart,bodyPosition,
      bodyRotation,jointAxis,mass,freeEffort,useSparseInertia,constraintSolver);
    (position,velocity) := A.integrateWith(mass,q,v,acceleration,damping,step,inertiaFactored,packedMass,
      velocitySolver,freeEffort+constraintEffort);
  end advanceWith;
  annotation(Documentation(info="<html>
<p>The articulated step consumes contact points and loads from a scene. Use <code>solve</code>
for the constrained acceleration and <code>advance</code> for a state update. Match the scene
sample to the pose used in the solve.</p>
</html>"));
end ContactDynamics;
