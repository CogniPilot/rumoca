// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within RumPakStd.Entities.UnitreeG1;
package Dynamics "Fixed-step dynamics in the G1 training coordinates"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  import Tree = Rumoca.MultiBodyLie;
  import Rig = RumPakStd.Entities.UnitreeG1.Data;

  function shiftedInertia "Shift a body's center of mass while preserving its central inertia"
    input Real original[6,6];
    input Real delta[3];
    output Real shifted[6,6];
  protected
    Real mass;
    Real x[3,3];
    Real firstMoment[3,3];
  algorithm
    mass := original[4,4];
    x := Tree.Math.skew(delta);
    firstMoment := original[1:3,4:6];
    shifted := original;
    shifted[1:3,1:3] := original[1:3,1:3] + x*transpose(firstMoment)
      + firstMoment*transpose(x) + mass*x*transpose(x);
    shifted[1:3,4:6] := firstMoment + mass*x;
    shifted[4:6,1:3] := transpose(shifted[1:3,4:6]);
  end shiftedInertia;

  function poses "Common poses for contact queries, dynamics and rendering"
    input Real q[36];
    input Real rootRotation[3,3];
    output Real position[30,3];
    output Real rotation[30,3,3];
  algorithm
    (position,rotation) := Tree.Math.revoluteTreePose(Rig.parent,Rig.offset,Rig.mount,
      Rig.axis,q[8:36],q[1:3],rootRotation,{Tree.Math.axisRotation(Rig.axis[i,:],q[i+7]) for i in 1:29});
  end poses;

  function bodyLoads "Propagate body origin velocities to evaluate the contact wrenches"
    input Real q[36];
    input Real v[35];
    input Real rootRotation[3,3];
    input Real footFriction = -1;
    input Real ground[66]=zeros(66);
    input Real boxes[:,7]=zeros(0,7);
    output Real wrench[30,6];
    output Integer active;
    output Real minGap;
  protected
    Real position[30,3];
    Real rotation[30,3,3];
    Real linear[30,3];
    Real angular[30,3];
    Integer p;
  algorithm
    (position,rotation) := poses(q,rootRotation);
    linear := zeros(30,3);
    angular := zeros(30,3);
    linear[1,:] := v[1:3];
    angular[1,:] := rootRotation*v[4:6];
    for i in 2:30 loop
      p := Rig.parent[i];
      linear[i,:] := linear[p,:]+cross(angular[p,:],position[i,:]-position[p,:]);
      angular[i,:] := angular[p,:]+(rotation[i,:,:]*Rig.axis[i-1,:])*v[i+5];
    end for;
    (wrench,active,minGap) := Contacts.wrenches(position,rotation,linear,angular,footFriction,ground,boxes);
  end bodyLoads;

  function drive "Clamped setpoints, effort limits and implicit velocity coefficients"
    import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
    input Real q[29];
    input Real v[29];
    input Real target[29];
    output Real effort[29];
    output Real effectiveArmature[29];
  protected
    Real command;
    Real demanded;
  algorithm
    for i in 1:29 loop
      command := min(Rig.controlRange[i,2],max(Rig.controlRange[i,1],target[i]));
      demanded := fma(Rig.kp[i],command-q[i],-Rig.kd[i]*v[i]);
      effort[i] := min(Rig.effortLimit[i],max(-Rig.effortLimit[i],demanded))-Rig.damping[i]*v[i];
      // The 3.17 fixture retains the implicit coefficient at the effort limit.
      effectiveArmature[i] := Rig.armature[i]+Rig.stepSize*(Rig.damping[i]+Rig.kd[i]);
    end for;
  end drive;

  function advance "One 5 ms physics step with desired joint angles in radians"
    input Real q[36];
    input Real v[35];
    input Real target[29];
    input Boolean enableContact = true;
    input Real footFriction = -1;
    input Real torsoOffset[3] = zeros(3) "torso_link center of mass offset in body axes";
    input Real ground[66]=zeros(66);
    input Real boxes[:,7]=zeros(0,7);
    output Real nextPosition[36];
    output Real nextVelocity[35];
    output Integer active;
    output Real minGap;
  protected
    Real rotation[3,3];
    Real speed[35];
    Real applied[29];
    Real diagonal[29];
    Real wrench[30,6];
    Real derivative[35];
    Real acceleration[35];
    Real inertia[30,6,6];
  algorithm
    rotation := Quat.to_DCM(Quat.normalize(q[4:7]));
    speed := cat(1,v[4:6],transpose(rotation)*v[1:3],v[7:35]);
    if enableContact then
      (wrench,active,minGap) := bodyLoads(q,v,rotation,footFriction,ground,boxes);
    else
      wrench := zeros(30,6);
      active := 0;
      minGap := 0;
    end if;
    (applied,diagonal) := drive(q[8:36],v[7:35],target);
    inertia := Rig.inertia;
    inertia[16,:,:] := shiftedInertia(Rig.inertia[16,:,:],torsoOffset);
    derivative := Tree.ArticulatedBody.acceleration(Rig.parent,Rig.offset,Rig.mount,Rig.axis,
      q[8:36],speed,inertia,diagonal,transpose(rotation)*Rig.gravity,cat(1,zeros(6),applied),
      bodyWrench=wrench);
    acceleration := cat(1,rotation*(derivative[4:6]+cross(speed[1:3],speed[4:6])),
      derivative[1:3],derivative[7:35]);
    nextVelocity := v+Rig.stepSize*acceleration;
    nextPosition := Tree.Integration.floatingPositionStep(q,nextVelocity,Rig.stepSize);
  end advance;
  annotation(Documentation(info="<html>
<p>Use <code>advance</code> for a 5 ms step with desired joint angles in radians.
<code>poses</code> provides the same geometry to contact queries and display, which helps
compare a visible foot placement with the computed support.</p>
</html>"));
end Dynamics;
