// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humanoid.Microduck;
partial model PartialArticulatedDynamics "Physical parameters and controls of the 15-hinge robot"
  import A = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  parameter A.Geometry rig = A.geometry() "Body and joint parameters of this MicroDuck";
  final parameter A.ReferenceInertia referenceInertia = A.referenceInertia(rig)
    "Contact and joint weights evaluated at zero hinge angles for this rig";
  parameter Real bodyInverseWeight[A.bodies] = referenceInertia.body[:,1]
    "Mean linear inverse inertia at each body centre of mass in the reference pose";
  parameter Real frictionCoefficient(min=0) = 1;
  parameter Boolean useConstraintDryFriction = false
    "Use Pollen's bounded joint-friction rows in place of the continuous servo approximation";
  parameter Boolean useConstraintJointLimits = useConstraintDryFriction
    "Assemble the Pollen hinge stops in the coupled contact solve";
  parameter Real jointInverseWeight[A.dofs](each min=0) = referenceInertia.coordinate
    "Inverse inertia used for scalar joint constraints in the reference pose";
  parameter Real initialPosition[A.positions] = cat(1, {0,0,0,1,0,0,0}, A.home);
  parameter Real initialVelocity[A.dofs] = zeros(A.dofs);
  parameter Boolean useSparseInertia = false "Choose leaf-first sparse factorization for rigid inertia";

  replaceable function solveConstraints = Rumoca.Collision.UnilateralSolver.newton
    constrainedby Rumoca.Collision.UnilateralSolver.Solve
    "Solve the assembled regularized contact, friction and limit rows";

  input Real action[A.hinges] = A.closedAction "Normalized servos, including the jaw at index 10";
  input Boolean usePolicyPosition = true;
  input Real policyPosition[A.hinges](each unit="rad") = A.home "Native walking-policy targets, with jaw slot skipped";
  input Real gravity[3](each unit="m/s2") = {0,0,-9.80665} "World ENU acceleration due to gravity";
  input Real externalEffort[A.dofs] = zeros(A.dofs) "World force, local trunk torque, and native joint torques";
  output Real position[A.positions] "World translation, body-to-world quaternion, and native joint angles";
  output Real velocity[A.dofs] "World translation rate, body angular rate, and native joint rates";
  output Real acceleration[A.dofs] "Generalized acceleration at the dynamics evaluation point";

protected
  final parameter Real jointDryFriction[A.dofs] = if useConstraintDryFriction then
    cat(1, zeros(6), fill(A.pollenDryFriction, A.jawJoint - 1), {0.0},
      fill(A.pollenDryFriction, A.hinges - A.jawJoint)) else zeros(A.dofs);
end PartialArticulatedDynamics;
