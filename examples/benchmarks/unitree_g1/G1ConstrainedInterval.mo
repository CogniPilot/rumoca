// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1ConstrainedInterval "Four held-control physics steps including warm acceleration"

  function forward
    input Real q[36], v[35], w[35], u[29], friction, torsoOffset[3];
    output Real state[440];
  protected
    Real position[36], velocity[35], warm[35];
    Integer iterations, contacts, rows, limits;
  algorithm
    position := q;
    velocity := v;
    warm := w;
    for tick in 1:4 loop
      (position,velocity,warm,iterations,contacts,rows,limits) := DeviceRounding.advance(
        position,velocity,warm,u,friction,torsoOffset,DeviceRounding.inverseNorm(position[4:7]));
      state[(tick-1)*110+1:tick*110] := cat(1,position,velocity,warm,
        {1.0*iterations,1.0*contacts,1.0*rows,1.0*limits});
    end for;
  end forward;

  input Real q[36] = RumPakStd.Entities.UnitreeG1.Data.home;
  input Real v[35] = zeros(35), w[35] = zeros(35), u[29] = zeros(29);
  input Real friction = 1, torsoOffset[3] = zeros(3);
  output Real result[440];
protected
  Clock tick = Clock(1, 50);
equation
  when tick then
    result = forward(sample(q),sample(v),sample(w),sample(u),sample(friction),sample(torsoOffset));
  end when;
end G1ConstrainedInterval;
