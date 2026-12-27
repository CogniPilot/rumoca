// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1WalkingTask "Shared 50 Hz G1 tracking task for paired learner measurements"
  import D = RumPakStd.Entities.UnitreeG1.Data;

  function target
    input Real action[29];
    output Real u[29];
  algorithm
    for i in 1:29 loop
      u[i] := D.home[i+7] + 0.20*min(1.0, max(-1.0, action[i]));
    end for;
  end target;

  function observeStep
    input Real q[36], v[35], warm[35], u[29];
    input Real initialize;
    output Real state[140] "Reset state, observation, reward and episode boundary";
  protected
    Real x[36], rate[35], effort, tilt, error, reward;
    Boolean ended, reset;
  algorithm
    // q[4:7] is the scalar-first root quaternion. The z projection of
    // the body up axis is 1 - tilt. Track a fixed 0.5 m/s world-x command.
    tilt := 2.0*(q[5]^2 + q[6]^2);
    ended := q[3] < 0.48 or tilt > 0.5;
    reset := initialize > 0 or ended;
    effort := 0;
    for i in 1:29 loop
      effort := effort + (u[i] - D.home[7+i])^2;
    end for;
    error := (v[1] - 0.5)^2 + v[2]^2;
    reward := if initialize > 0 then 0.0 else if ended then -1.0 else
      0.02*(exp(-4.0*error) + 0.5 - tilt - 0.01*effort);
    x := if reset then D.home else q;
    rate := if reset then zeros(35) else v;
    state[1:36] := x;
    state[37:71] := rate;
    state[72:106] := if reset then zeros(35) else warm;
    // Eight torso signals, then positions and rates for the twelve leg joints.
    state[107] := 2.0*(x[5]*x[7] - x[4]*x[6]);
    state[108] := 2.0*(x[6]*x[7] + x[4]*x[5]);
    state[109] := x[3] - D.home[3];
    state[110] := rate[1] - 0.5;
    state[111] := rate[2];
    state[112:114] := rate[4:6];
    for i in 1:12 loop
      state[114+i] := x[i+7] - D.home[i+7];
      state[126+i] := 0.05*rate[i+6];
    end for;
    state[139] := reward;
    state[140] := if ended and initialize <= 0 then 1.0 else 0.0;
  end observeStep;

  input Real q[36] = D.home, v[35] = zeros(35), warm[35] = zeros(35);
  input Real action[29] = zeros(29), held[29] = zeros(29), initialize = 0;
  output Real command[29], result[140];
protected
  Clock control = Clock(1, 50);
equation
  when control then
    command = target(sample(action));
    result = observeStep(sample(q), sample(v), sample(warm), sample(held), sample(initialize));
  end when;
end G1WalkingTask;
