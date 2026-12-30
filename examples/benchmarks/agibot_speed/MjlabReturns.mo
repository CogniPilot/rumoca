// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within;
model MjlabReturns "RSL-RL returns and whole-rollout advantage normalization"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function estimate "One reverse step of PPO.compute_returns, with timeout-adjusted rewards"
    input Real reward, done, value, nextValue, nextAdvantage;
    output Real result[3] "GAE carry, stored return, unnormalized advantage";
  protected
    Real discount, delta;
  algorithm
    discount := (1.0 - done) * 0.99;
    delta := (reward + discount * nextValue) - value;
    result[1] := delta + (discount * 0.95) * nextAdvantage;
    result[2] := result[1] + value;
    // RSL-RL computes this difference after storing the binary32 return.
    result[3] := result[2] - value;
  end estimate;

  function bootstrapTimeout "RSL-RL process_env_step uses the current value on time limits"
    input Real transition[3] "Reward, current value, time limit flag";
    output Real adjusted;
  algorithm
    adjusted := transition[1] + 0.99 * (transition[2] * transition[3]);
  end bootstrapTimeout;

  function add
    input Real left, right;
    output Real total;
  algorithm
    total := left + right;
  end add;

  function observe "Welford update of the mean, centered sum of squares and count"
    input Real prior[3], x;
    output Real moments[3];
  protected
    Real delta;
  algorithm
    moments[3] := prior[3] + 1.0;
    delta := x - prior[1];
    moments[1] := prior[1] + delta / moments[3];
    moments[2] := fusedMultiplyAdd(delta, x - moments[1], prior[2]);
  end observe;

  function combineMoments "Parallel Welford merge of two nonempty groups"
    input Real left[3], right[3];
    output Real moments[3];
  protected
    Real delta, fraction;
  algorithm
    moments[3] := left[3] + right[3];
    delta := right[1] - left[1];
    fraction := right[3] / moments[3];
    moments[1] := fusedMultiplyAdd(delta, fraction, left[1]);
    moments[2] := fusedMultiplyAdd((delta*delta) * left[3], fraction, left[2] + right[2]);
  end combineMoments;

  function statistics "Separate mean reduction and sample standard deviation"
    input Real total, centeredSum;
    input Integer count(min=2);
    output Real result[2];
  algorithm
    result[1] := total * (1.0 / count);
    result[2] := sqrt(centeredSum / (count - 1));
  end statistics;

  function normalize
    input Real x, stats[2];
    output Real y;
  algorithm
    y := (x - stats[1]) / (stats[2] + 1e-8);
  end normalize;

  function addRows
    input Integer previousCount(min=0), rows(min=1);
    output Integer newCount;
  algorithm
    newCount := previousCount + rows;
  end addRows;

  function updateStatistics "RSL-RL empirical normalization of one observation feature"
    input Real total, centeredSum, oldMean, oldVariance;
    input Integer rows(min=1), newCount(min=1);
    output Real result[3] "Running mean, population variance and standard deviation";
  protected
    Real batchMean, batchVariance, rate, delta;
  algorithm
    batchMean := total * (1.0 / rows);
    batchVariance := centeredSum / rows;
    rate := (1.0 * rows) / newCount;
    delta := batchMean - oldMean;
    result[1] := oldMean + rate * delta;
    // The correction uses the updated mean. Keep the subtraction even when rate is one.
    result[2] := oldVariance + rate * ((batchVariance - oldVariance) + delta * (batchMean - result[1]));
    result[3] := sqrt(result[2]);
  end updateStatistics;

  parameter Integer horizon = 24 annotation(Evaluate=false);
  parameter Integer rslVersion = 50502 "RSL-RL release selecting observation and reduction order" annotation(Evaluate=false);
  parameter Integer features = 32 annotation(Evaluate=false);
  input Real reward = 0, done = 0, value = 0, nextValue = 0, nextAdvantage = 0;
  input Real left[3] = {0,0,1}, right[3] = {0,0,1}, stats[2] = {0,1};
  input Integer count(min=2) = 96, previousCount(min=0) = 0;
  input Real oldMean = 0, oldVariance = 1;
  input Real timeout = 0;
  output Real adjusted;
  output Integer newCount;
  output Real running[3];
  output Real stepResult[3], observed[3], merged[3], total, summary[2], standardized;
protected
  Clock update = Clock(1,50);
equation
  when update then
    adjusted = bootstrapTimeout({sample(reward),sample(value),sample(timeout)});
    stepResult = estimate(sample(reward),sample(done),sample(value),sample(nextValue),sample(nextAdvantage));
    total = add(sample(value),sample(nextValue));
    observed = observe(sample(left),sample(value));
    merged = combineMoments(sample(left),sample(right));
    summary = statistics(sample(value),sample(nextValue),sample(count));
    standardized = normalize(sample(value),sample(stats));
    newCount = addRows(sample(previousCount),sample(count));
    running = updateStatistics(sample(value),sample(nextValue),sample(oldMean),sample(oldVariance),
      sample(count),newCount);
  end when;
end MjlabReturns;
