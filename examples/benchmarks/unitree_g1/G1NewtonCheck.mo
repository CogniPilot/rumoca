// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1NewtonCheck "Untimed Newton factors and accelerations at budgets one and two"
  import Rig = RumPakStd.Entities.UnitreeG1.Data;

  function evaluate
    input Real q[36], v[35], w[35], u[29], friction, torsoOffset[3];
    output Real state[1400];
  protected
    Real warm[35], advanced[35], lower[35,35];
    Integer iterations, k;
  algorithm
    k := 0;
    state := zeros(1400);
    for cap in 1:2 loop
      (,,warm,iterations,,,,advanced,,,,,,lower) := DeviceRounding.advance(
        q,v,w,u,friction,torsoOffset,DeviceRounding.inverseNorm(q[4:7]),cap);
      assert(iterations >= 1 and iterations <= cap, "Invalid Newton iteration count");
      state[k+1:k+35] := warm;
      state[k+36:k+70] := advanced;
      k := k+70;
      for i in 1:35 loop
        for j in 1:i loop
          k := k+1;
          state[k] := lower[i,j];
        end for;
      end for;
    end for;
    assert(k == size(state,1), "Incomplete Newton factor");
  end evaluate;

  input Real q[36] = Rig.home;
  input Real v[35] = zeros(35), w[35] = zeros(35), u[29] = zeros(29);
  input Real friction = 1, torsoOffset[3] = zeros(3);
  output Real result[1400];
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    result = evaluate(sample(q),sample(v),sample(w),sample(u),sample(friction),sample(torsoOffset));
  end when;
end G1NewtonCheck;
