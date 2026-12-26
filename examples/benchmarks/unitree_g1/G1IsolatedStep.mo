// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1IsolatedStep "Untimed single step from each recorded pre-step state"

  function diagnose
    input Real q[36], v[35], w[35], u[29], friction, torsoOffset[3];
    output Real state[721];
  protected
    Real position[36], velocity[35], warm[35], advanced[35], gap[64], weight[192], reference[192];
    Integer iterations, contacts, rows, limits, ids[64], slots[64];
  algorithm
    (position,velocity,warm,iterations,contacts,rows,limits,advanced,ids,slots,gap,weight,reference) :=
      DeviceRounding.advance(q,v,w,u,friction,torsoOffset,DeviceRounding.inverseNorm(q[4:7]));
    state[1:145] := cat(1,position,velocity,warm,
      {1.0*iterations,1.0*contacts,1.0*rows,1.0*limits},advanced);
    for k in 1:64 loop
      state[145+3*k-2] := if k <= contacts then 1.0*ids[k]-1 else -1;
      state[145+3*k-1] := if k <= contacts then 1.0*slots[k] else -1;
      state[145+3*k] := gap[k];
    end for;
    state[338:529] := weight;
    state[530:721] := reference;
  end diagnose;

  input Real q[36] = RumPakStd.Entities.UnitreeG1.Data.home;
  input Real v[35] = zeros(35), w[35] = zeros(35), u[29] = zeros(29);
  input Real friction = 1, torsoOffset[3] = zeros(3);
  output Real result[721];
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    result = diagnose(sample(q),sample(v),sample(w),sample(u),sample(friction),sample(torsoOffset));
  end when;
end G1IsolatedStep;
