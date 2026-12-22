// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humanoid.Microduck;
model ContinuousArticulatedPlant "Continuous reduced-coordinate MicroDuck with external scene contacts"
  import A = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  import Quat = Rumoca.LieGroups.SO3.Quat;
  extends PartialArticulatedDynamics(
    position(each fixed=true, start=cat(1, initialPosition[1:3],
      Quat.normalize(initialPosition[4:7]), initialPosition[8:A.positions])),
    velocity(each fixed=true, start=initialVelocity));
  extends Rumoca.Simulation.Robotics.SurfaceContactInputs;
  parameter Real contactReferenceStep(min=0,unit="s") = 0
    "Reference duration for the contact law's time-constant floor";
  output Real soleForce[2](each unit="N") "World vertical contact load of each sole";

protected
  function evaluateDynamics "Evaluate the generalized acceleration and contact loads at a trial point"
    input A.Geometry rig;
    input Real position[A.positions];
    input Real velocity[A.dofs];
    input Real action[A.hinges];
    input Boolean usePolicyPosition;
    input Real policyPosition[A.hinges];
    input Real gravity[3];
    input Real externalEffort[A.dofs];
    input Real point[:, 3];
    input Real normal[size(point, 1), 3];
    input Real gap[size(point, 1)];
    input Integer body[size(point, 1)];
    input Integer contactCount;
    input Real contactReferenceStep(unit="s");
    input Real frictionCoefficient;
    input Real bodyInverseWeight[A.bodies];
    input Real jointDryFriction[A.dofs];
    input Real jointInverseWeight[A.dofs];
    input Boolean useConstraintDryFriction;
    input Boolean useConstraintJointLimits;
    input Boolean useSparseInertia;
    input Rumoca.Collision.UnilateralSolver.Solve constraintSolver;
    output Real acceleration[A.dofs];
    output Real soleForce[2];
  protected
    Real physicalPosition[A.positions];
    Real mass[A.dofs, A.dofs];
    Real bias[A.dofs];
    Real servo[A.dofs];
    Real bodyPosition[A.bodies, 3];
    Real bodyRotation[A.bodies, 3, 3];
    Real jointAxis[A.hinges, 3];
  algorithm
    physicalPosition := cat(1, position[1:3], Quat.normalize(position[4:7]), position[8:A.positions]);
    (mass, bias, servo, bodyPosition, bodyRotation, jointAxis, ) := A.motionSystem(
      rig, physicalPosition, velocity, action, usePolicyPosition, policyPosition, gravity,
      smoothDryFriction=not useConstraintDryFriction, penaltyStops=not useConstraintJointLimits);
    (acceleration, soleForce, , , , ) := ContactDynamics.constrainedAcceleration(
      point, normal, gap, body, contactCount, contactReferenceStep,
      frictionCoefficient, bodyInverseWeight, jointDryFriction, jointInverseWeight, useConstraintJointLimits,
      physicalPosition, velocity, zeros(A.dofs), false, bodyPosition, bodyRotation, jointAxis, mass,
      servo + externalEffort - bias, useSparseInertia, constraintSolver);
  end evaluateDynamics;

equation
  der(position) = cat(1,velocity[1:3],Quat.kinematics(position[4:7],velocity[4:6]),velocity[7:A.dofs]);
  der(velocity) = acceleration;
  (acceleration, soleForce) = evaluateDynamics(
    rig, position, velocity, action, usePolicyPosition, policyPosition, gravity, externalEffort,
    contactPoint, contactNormal, contactGap, contactBody, activeContacts, contactReferenceStep,
    frictionCoefficient, bodyInverseWeight, jointDryFriction, jointInverseWeight,
    useConstraintDryFriction, useConstraintJointLimits, useSparseInertia, function solveConstraints());

  annotation(Documentation(info="<html><p>FMI Model Exchange exposes the position and velocity derivatives.
The importer selects the integrator. Co-Simulation can compose the same dynamics with a selected method.
The contact reference step controls physical regularization separately from the integration step, and
trial calls evaluate the supplied scene inputs without updating any accepted solver history.</p></html>"));
end ContinuousArticulatedPlant;
