// SPDX-License-Identifier: Apache-2.0
within Rumoca.Systems.Humanoid.Microduck;
partial model PartialArticulatedPlant "Physical parameters, controls and sampled state of the 15-hinge robot"
  import A = Rumoca.Systems.Humanoid.Microduck.ArticulatedMechanics;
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
  parameter Integer physicsStepsPerTick(min=1,max=4) = 1;
  parameter Real initialPosition[A.positions] =
    cat(1, {0,0,0,1,0,0,0}, A.home);
  parameter Real initialVelocity[A.dofs] = zeros(A.dofs);
  parameter Real initialAcceleration[A.dofs] = zeros(A.dofs);
  parameter Boolean useWarmStart = true;
  parameter Boolean useSparseInertia = false "Choose leaf-first sparse factorization for rigid inertia";

  replaceable function solveConstraints = Rumoca.Collision.UnilateralSolver.newton
    constrainedby Rumoca.Collision.UnilateralSolver.Solve
    "Solve the assembled regularized contact, friction and limit rows";
  replaceable function integrateVelocity = Rumoca.MultiBodyLie.Integration.dampedEulerVelocity
    constrainedby Rumoca.MultiBodyLie.Integration.VelocityStep
    "Advance the generalized velocities used by the configuration update";

  input Real action[A.hinges] = A.closedAction "Normalized servos, including the jaw at index 10";
  input Boolean usePolicyPosition = true;
  input Real policyPosition[A.hinges] = A.home "Native walking-policy targets, with jaw slot skipped";
  input Real gravity[3] = {0,0,-9.80665};
  input Real externalEffort[A.dofs] = zeros(A.dofs) "World force, local trunk torque, and native joint torques";
  output Real position[A.positions];
  output Real velocity[A.dofs];
  output Real acceleration[A.dofs];
  discrete output Integer contactCount(start=0,fixed=true) "Active contact points at the last substep";
  discrete output Real soleForce[2](each start=0,each fixed=true) "Actual vertical ENU contact load of each sole";
  discrete output Boolean solverConverged(start=true,fixed=true);

protected
  constant Real step(unit="s") = 0.005;
  final parameter Real period(unit="s") = physicsStepsPerTick * step;
  final parameter Real jointDryFriction[A.dofs] = if useConstraintDryFriction then
    cat(1, zeros(6), fill(A.pollenDryFriction, A.jawJoint - 1), {0.0},
      fill(A.pollenDryFriction, A.hinges - A.jawJoint)) else zeros(A.dofs);
  discrete Boolean stepped(start=false,fixed=true);
  discrete Real q[A.positions](each start=0,each fixed=true);
  discrete Real v[A.dofs](each start=0,each fixed=true);
  discrete Real a[A.dofs](each start=0,each fixed=true);

equation
  position = if stepped then q else initialPosition;
  velocity = if stepped then v else initialVelocity;
  acceleration = if stepped then a else initialAcceleration;
end PartialArticulatedPlant;
