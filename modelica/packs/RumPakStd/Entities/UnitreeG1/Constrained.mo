// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within RumPakStd.Entities.UnitreeG1;
package Constrained "Floating-base G1 with pyramidal contact and joint limits"
  import Tree = Rumoca.MultiBodyLie;
  import Rig = RumPakStd.Entities.UnitreeG1.Data;

  function manifold "Enumerate active frames and apply the randomized sole friction"
    input Real position[30,3], orientation[30,4], footFriction;
    output Integer contacts, ids[64], slots[64];
    output Real gap[64];
    output Integer pairs[64,2], dimension[64];
    output Real point[64,3], basis[64,3,3], friction[64];
  algorithm
    (contacts,pairs,ids,slots,point,basis,gap) := Tree.CapsuleManifold.collect(64,
      position,orientation,Rig.body,Rig.geomCenter,Rig.geomOrientation,Rig.geomHalfLength,
      Rig.radius,Rig.pair);
    dimension := fill(1,64);
    friction := zeros(64);
    for k in 1:64 loop
      if k > contacts then
        break;
      end if;
      dimension[k] := Rig.contactDimension[ids[k]];
      friction[k] := Contacts.slidingCoefficient(ids[k],footFriction);
    end for;
  end manifold;

  function implicitMass "Implicit derivative retained at effort limits in the 3.17 fixture"
    import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
    input Real mass[35,35];
    output Real damped[35,35];
  algorithm
    damped := mass;
    for j in 1:29 loop
      damped[j+6,j+6] := fma(Rig.stepSize,Rig.damping[j]+Rig.kd[j],mass[j+6,j+6]);
    end for;
  end implicitMass;

  function systemAtPose "Mass, drive and constraint rows for one sampled ECS contact prefix"
    input Real q[36], v[35], target[29], torsoOffset[3], gravity[3];
    input Real position[30,3], orientation[30,4], axis[29,3], rotation[30,3,3];
    input Integer contacts, pairs[64,2], dimension[64];
    input Real point[64,3], basis[64,3,3], friction[64], gap[64];
    output Real mass[35,35], force[35], J[93,3,Rig.maxContactColumns];
    output Integer column[93,Rig.maxContactColumns], edges[93];
    output Real mu[93], weight[192], reference[192];
    output Integer rows, limits;
  protected
    Real center[30,3], bias[35], effort[29];
  algorithm
    center := Rig.center;
    center[16,:] := center[16,:]+torsoOffset;
    (mass,bias) := Tree.RootFrame.massAndBias(Rig.parent,position,orientation,rotation,
      axis,Rig.bodyMass,center,Rig.principal,Rig.inertiaOrientation,Rig.armature,v,gravity);
    effort := Dynamics.drive(q[8:36],v[7:35],target);
    (J,column,edges,mu,weight,reference,rows,limits) := Tree.PyramidBlocks.assemble(192,
      Rig.parent,position,rotation[1,:,:],axis,Rig.bodyInvWeight,Rig.hingeInvWeight,
      q[8:36],Rig.jointRange,v,contacts,pairs,dimension,point,basis,friction,gap,
      Rig.solref,Rig.solimp,Rig.stepSize,Rig.maxContactColumns);
    force := cat(1,zeros(6),effort)-bias;
  end systemAtPose;

  function assemble "Prepare the mass, generalized effort and active constraints of one step"
    input Real q[36], v[35], target[29], footFriction, torsoOffset[3], inverseNorm;
    output Real mass[35,35], force[35], J[93,3,Rig.maxContactColumns];
    output Integer column[93,Rig.maxContactColumns], edges[93];
    output Real mu[93], weight[192], reference[192];
    output Integer contacts, rows, limits;
    output Integer ids[64], slots[64];
    output Real gap[64];
  protected
    Real position[30,3], orientation[30,4], rotation[30,3,3], axis[29,3];
    Integer pairs[64,2], dimension[64];
    Real point[64,3], basis[64,3,3], friction[64];
  algorithm
    (position,orientation,axis,rotation) := Tree.FusedKinematics.poses(Rig.parent,
      Rig.offset,Rig.mountOrientation,Rig.axis,q,inverseNorm);
    (contacts,ids,slots,gap,pairs,dimension,point,basis,friction) :=
      manifold(position,orientation,footFriction);
    (mass,force,J,column,edges,mu,weight,reference,rows,limits) := systemAtPose(
      q,v,target,torsoOffset,Rig.gravity,position,orientation,axis,rotation,
      contacts,pairs,dimension,point,basis,friction,gap);
  end assemble;

  function integrateRate "Apply the implicit damping and advance a floating tree"
    import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
    replaceable function integrate = Rumoca.MultiBodyLie.FusedKinematics.floatingStep;
    replaceable function linearSolve = Rumoca.MultiBodyLie.ColumnCholesky.solve;
    input Real q[36], v[35], mass[35,35], rate[35];
    output Real nextPosition[36], nextVelocity[35], advanced[35];
  algorithm
    advanced := linearSolve(implicitMass(mass),rate);
    nextVelocity := {fma(Rig.stepSize,advanced[i],v[i]) for i in 1:35};
    nextPosition := integrate(q,nextVelocity,Rig.stepSize);
  end integrateRate;

  function advance "One constrained 5 ms implicit joint-damping step"
    replaceable function applyRate = RumPakStd.Entities.UnitreeG1.Constrained.integrateRate;
    replaceable function newton = Rumoca.MultiBodyLie.UnilateralNewton.solve;
    input Real q[36], v[35], warm[35], target[29], footFriction, torsoOffset[3];
    input Real inverseNorm = 1/sqrt(Tree.FusedKinematics.normSquared(q[4:7]))
      "Keep the integrator's incoming quaternion separate from the normalized pose";
    input Integer iterationBudget = 10 "Maximum Newton iterations in this step";
    output Real nextPosition[36], nextVelocity[35], nextWarm[35];
    output Integer iterations, contacts, rows, limits;
    output Real advanced[35] "Acceleration used by the velocity integrator after joint damping";
    output Integer ids[64], slots[64] "Contact identities before row expansion";
    output Real gap[64];
    output Real weight[192], reference[192] "Constraint weights and desired accelerations in solver order";
    output Real directionFactor[35,35] "Lower factor used to obtain the last search direction";
  protected
    Real mass[35,35], force[35], rate[35];
    Real J[93,3,Rig.maxContactColumns], mu[93];
    Integer column[93,Rig.maxContactColumns], edges[93];
  algorithm
    (mass,force,J,column,edges,mu,weight,reference,contacts,rows,limits,ids,slots,gap) :=
      assemble(q,v,target,footFriction,torsoOffset,inverseNorm);
    (nextWarm,rate,iterations,directionFactor) := newton(mass,force,
      warm,J,column,edges,mu,weight,reference,rows,Rig.meanInertia,iterationBudget,1e-8,limits);
    (nextPosition,nextVelocity,advanced) := applyRate(q,v,mass,rate);
  end advance;
end Constrained;
