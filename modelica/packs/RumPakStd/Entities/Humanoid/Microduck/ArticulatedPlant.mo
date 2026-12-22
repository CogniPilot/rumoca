// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humanoid.Microduck;
model ArticulatedPlant "Clocked 15-hinge robot driven by the contacts and loads of its environment"
  import A = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  extends PartialArticulatedPlant(final physicsStepsPerTick=1);
  extends Rumoca.Simulation.Robotics.SurfaceContactInputs;
  replaceable function sampleScene = SceneQuery.useExternalInputs constrainedby SceneQuery.queryScene
    "Evaluate scene contacts and applied loads at the start of the physics step";

protected
  function advanceSample "Advance from the state used to sample contacts and generalized effort"
    input SceneQuery.queryScene query;
    input A.Geometry rig;
    input Real q[A.positions];
    input Real v[A.dofs];
    input Real warm[A.dofs];
    input Real action[A.hinges];
    input Boolean usePolicyPosition;
    input Real policyPosition[A.hinges];
    input Real gravity[3];
    input Real externalEffort[A.dofs];
    input Real point[:,3];
    input Real normal[size(point,1),3];
    input Real gap[size(point,1)];
    input Integer body[size(point,1)];
    input Integer count;
    input Real step(unit="s");
    input Real frictionCoefficient;
    input Real bodyInverseWeight[A.bodies];
    input Real jointDryFriction[A.dofs];
    input Real jointInverseWeight[A.dofs];
    input Boolean useConstraintDryFriction;
    input Boolean useConstraintJointLimits;
    input Boolean useWarmStart;
    input Boolean useSparseInertia;
    input Rumoca.Collision.UnilateralSolver.Solve constraintSolver;
    input Rumoca.MultiBodyLie.Integration.VelocityStep velocitySolver;
    output Real position[A.positions];
    output Real velocity[A.dofs];
    output Real acceleration[A.dofs];
    output Real soleForce[2];
    output Boolean converged;
    output Integer effectiveCount;
  protected
    Real mass[A.dofs,A.dofs];
    Real bias[A.dofs];
    Real servo[A.dofs];
    Real bodyPosition[A.bodies,3];
    Real bodyRotation[A.bodies,3,3];
    Real jointAxis[A.hinges,3];
    Real damping[A.dofs];
    Real effectivePoint[size(point,1),3];
    Real effectiveNormal[size(point,1),3];
    Real effectiveGap[size(point,1)];
    Integer effectiveBody[size(point,1)];
    Real effectiveEffort[A.dofs];
  algorithm
    (mass,bias,servo,bodyPosition,bodyRotation,jointAxis,damping) := A.motionSystem(
      rig,q,v,action,usePolicyPosition,policyPosition,gravity,
      smoothDryFriction=not useConstraintDryFriction,penaltyStops=not useConstraintJointLimits);
    (effectivePoint,effectiveNormal,effectiveGap,effectiveBody,effectiveCount,effectiveEffort) :=
      query(rig,q,v,bodyPosition,bodyRotation,jointAxis,gravity,point,normal,gap,body,count,externalEffort);
    (position,velocity,acceleration,soleForce,converged) := ContactDynamics.advanceWith(
      effectivePoint,effectiveNormal,effectiveGap,effectiveBody,effectiveCount,step,
      frictionCoefficient,bodyInverseWeight,jointDryFriction,
      jointInverseWeight,useConstraintJointLimits,q,v,warm,useWarmStart,bodyPosition,bodyRotation,
      jointAxis,mass,damping,servo + effectiveEffort - bias,useSparseInertia,constraintSolver,velocitySolver);
  end advanceSample;

equation
  when sample(period,period) then
    stepped = true;
    (q,v,a,soleForce,solverConverged,contactCount) = advanceSample(function sampleScene(),rig,
      if pre(stepped) then pre(q) else initialPosition, if pre(stepped) then pre(v) else initialVelocity,
      if pre(stepped) then pre(a) else initialAcceleration,action,usePolicyPosition,policyPosition,gravity,
      externalEffort,contactPoint,contactNormal,contactGap,contactBody,
      activeContacts,step,frictionCoefficient,bodyInverseWeight,jointDryFriction,jointInverseWeight,
      useConstraintDryFriction,useConstraintJointLimits,useWarmStart,useSparseInertia,
      function solveConstraints(),function integrateVelocity());
  end when;
  annotation(Documentation(info="<html><p>The default scene query uses the external contact and effort inputs.
For an in-model scene, redeclare <code>sampleScene</code> with a pure function implementing
<code>SceneQuery.queryScene</code>. Bind extra parameters or scene inputs in the redeclaration.
The query receives the same start-of-step pose and velocity as the solver and runs within the sampled advance.</p></html>"));
end ArticulatedPlant;
