// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within;
model MjlabSchedule "Adaptive learning rate and Adam corrections per PPO minibatch"
  function schedule "RSL-RL adaptive KL schedule and PyTorch noncapturable Adam"
    input Real klMean, previousRate;
    input Integer step(min=1) "One-based Adam update";
    output Real result[3] "New rate, negative step size and second-moment divisor";
  protected
    // PyTorch compares the binary32 mean against thresholds rounded to its dtype.
    // Multiplying or dividing the rounded target by two preserves that rounding.
    constant Real target = 0.00999999977648258209228515625 "0.01 rounded to binary32";
    Real rate;
  algorithm
    rate := if klMean > 2 * target then max(1e-5, previousRate / 1.5)
            elseif klMean < target / 2 and klMean > 0 then min(1e-2, previousRate * 1.5)
            else previousRate;
    result[1] := rate;
    result[2] := -(rate / (1.0 - 0.9^step));
    result[3] := sqrt(1.0 - 0.999^step);
  end schedule;

  input Real klMean = 0, previousRate = 0.001;
  input Integer step(min=1) = 1;
  output Real update[3];
protected
  Clock minibatch = Clock(1, 50);
equation
  when minibatch then
    update = schedule(sample(klMean), sample(previousRate), sample(step));
  end when;
end MjlabSchedule;
