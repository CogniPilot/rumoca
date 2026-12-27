// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1Control "Held action and one final state for the G1 forward timer"
  function forward
    input Real q[36], v[35], w[35], u[29], friction, torsoOffset[3];
    output Real state[109] "Final q, v, warm acceleration, iterations, contacts and rows";
  protected
    Real position[36], velocity[35], warm[35];
    Integer iterations, contacts, rows;
  algorithm
    position := q;
    velocity := v;
    warm := w;
    for tick in 1:4 loop
      (position,velocity,warm,iterations,contacts,rows) := DeviceRounding.advance(
        position,velocity,warm,u,friction,torsoOffset,DeviceRounding.inverseNorm(position[4:7]));
    end for;
    state := cat(1,position,velocity,warm,{1.0*iterations,1.0*contacts,1.0*rows});
  end forward;

  input Real q[36] = RumPakStd.Entities.UnitreeG1.Data.home;
  input Real v[35] = zeros(35), w[35] = zeros(35), u[29] = zeros(29);
  input Real friction = 1, torsoOffset[3] = zeros(3);
  output Real result[109];
protected
  Clock tick = Clock(1, 50);
equation
  when tick then
    result = forward(sample(q),sample(v),sample(w),sample(u),sample(friction),sample(torsoOffset));
  end when;
end G1Control;
