// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1SmoothCheck "Untimed smooth force, acceleration and damped mass factor"
  import G1 = RumPakStd.Entities.UnitreeG1;
  import Tree = Rumoca.MultiBodyLie;
  import Rig = RumPakStd.Entities.UnitreeG1.Data;

  function evaluate
    input Real q[36], v[35], w[35], u[29], friction, torsoOffset[3];
    output Real state[700];
  protected
    Real position[30,3], orientation[30,4], axis[29,3], rotation[30,3,3];
    Real center[30,3], mass[35,35], bias[35], effort[29], force[35];
    Real damped[35,35], scratch[35], lower[35,35];
    Integer k;
  algorithm
    assert(friction >= 0, "Negative sole friction in the recorded input");
    (position,orientation,axis,rotation) := Tree.FusedKinematics.poses(Rig.parent,
      Rig.offset,Rig.mountOrientation,Rig.axis,q,DeviceRounding.inverseNorm(q[4:7]));
    center := Rig.center;
    center[16,:] := center[16,:]+torsoOffset;
    (mass,bias) := Tree.RootFrame.massAndBias(Rig.parent,position,orientation,rotation,
      axis,Rig.bodyMass,center,Rig.principal,Rig.inertiaOrientation,Rig.armature,v,Rig.gravity);
    effort := G1.Dynamics.drive(q[8:36],v[7:35],u);
    force := cat(1,zeros(6),effort)-bias;
    state := zeros(700);
    state[1:35] := force;
    state[36:70] := DeviceRounding.solve(mass,force);
    damped := G1.Constrained.implicitMass(mass);
    (scratch,lower) := DeviceRounding.solve(damped,w);
    k := 70;
    for i in 1:35 loop
      for j in 1:i loop
        k := k+1;
        state[k] := lower[i,j];
      end for;
    end for;
    assert(k == size(state,1), "Incomplete G1 lower triangle");
  end evaluate;

  input Real q[36] = Rig.home;
  input Real v[35] = zeros(35), w[35] = zeros(35), u[29] = zeros(29);
  input Real friction = 1, torsoOffset[3] = zeros(3);
  output Real result[700];
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    result = evaluate(sample(q),sample(v),sample(w),sample(u),sample(friction),sample(torsoOffset));
  end when;
end G1SmoothCheck;
