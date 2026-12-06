// SPDX-License-Identifier: Apache-2.0
within Rumoca.Systems.Humanoid.Microduck;
model ArticulatedPlant "Clocked 15-hinge robot driven by the contacts and loads of its environment"
  import A = Rumoca.Systems.Humanoid.Microduck.ArticulatedMechanics;
  extends PartialArticulatedPlant(final physicsStepsPerTick=1);
  extends Rumoca.Simulation.SurfaceContactInputs;

protected
  function advanceSample "Advance from the state used to sample contacts and generalized effort"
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
    output Real position[A.positions];
    output Real velocity[A.dofs];
    output Real acceleration[A.dofs];
    output Real soleForce[2];
    output Boolean converged;
  protected
    Real mass[A.dofs,A.dofs];
    Real bias[A.dofs];
    Real servo[A.dofs];
    Real bodyPosition[A.bodies,3];
    Real bodyRotation[A.bodies,3,3];
    Real jointAxis[A.hinges,3];
    Real damping[A.dofs];
  algorithm
    (mass,bias,servo,bodyPosition,bodyRotation,jointAxis,damping) := A.motionSystem(
      rig,q,v,action,usePolicyPosition,policyPosition,gravity,
      smoothDryFriction=not useConstraintDryFriction,penaltyStops=not useConstraintJointLimits);
    (position,velocity,acceleration,soleForce,converged) := ContactDynamics.advance(
      point,normal,gap,body,count,step,frictionCoefficient,bodyInverseWeight,jointDryFriction,
      jointInverseWeight,useConstraintJointLimits,q,v,warm,useWarmStart,bodyPosition,bodyRotation,
      jointAxis,mass,damping,servo + externalEffort - bias,useSparseInertia);
  end advanceSample;

equation
  when sample(period,period) then
    stepped = true;
    contactCount = activeContacts;
    (q,v,a,soleForce,solverConverged) = advanceSample(rig,
      if pre(stepped) then pre(q) else initialPosition, if pre(stepped) then pre(v) else initialVelocity,
      if pre(stepped) then pre(a) else initialAcceleration,action,usePolicyPosition,policyPosition,gravity,
      externalEffort,contactPoint,contactNormal,contactGap,contactBody,
      activeContacts,step,frictionCoefficient,bodyInverseWeight,jointDryFriction,jointInverseWeight,
      useConstraintDryFriction,useConstraintJointLimits,useWarmStart,useSparseInertia);
  end when;
end ArticulatedPlant;
