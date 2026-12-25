// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within;
model MicroDuckPolicySignals "FlatWalking signals for a linear policy at 50 Hz"
  import Task = RumPakStd.Entities.Microduck.FlatWalking;
  import Plant = RumPakStd.Entities.Microduck.ArticulatedMechanics;

  function observe "Bias, body gyro, gravity, 15 joint deviations and 10 leg rates"
    input Real position[22], velocity[21];
    output Real features[32];
  protected
    Real channels[54];
  algorithm
    channels := Task.observe(position,velocity,{0.25,0,0},zeros(15));
    features := cat(1,{1.0},channels[4:24],channels[25:29],channels[35:39]);
  end observe;

  function delayedTarget "Hold the last decision's joint offsets through four BAM ticks"
    input Real previousAction[15];
    output Real target[15];
  algorithm
    target := Plant.home + previousAction;
  end delayedTarget;

  function assess "Evaluate the integrated pose and penalize changes in commanded action"
    input Real position[22], velocity[21], action[15], previousAction[15];
    output Real outcome[2] "FlatWalking score and fall indicator";
  protected
    Real score;
    Boolean fallen;
  algorithm
    (score,fallen) := Task.reward(position,velocity,{0.25,0,0},action,previousAction);
    outcome := {score,if fallen then 1.0 else 0.0};
  end assess;

  input Real position[22] = zeros(22), velocity[21] = zeros(21);
  input Real action[15] = zeros(15), previousAction[15] = zeros(15);
  output Real observation[32], target[15], outcome[2];
protected
  Clock decision = Clock(1,50);
equation
  when decision then
    observation = observe(sample(position),sample(velocity));
    target = delayedTarget(sample(previousAction));
    outcome = assess(sample(position),sample(velocity),sample(action),sample(previousAction));
  end when;
end MicroDuckPolicySignals;
