// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within;
model MjlabGradient "Reverse-mode operators for the flat velocity PPO minibatch"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function add
    input Real a, b;
    output Real y;
  algorithm
    y := a + b;
  end add;

  function normSquare
    input Real pair[2] "Accumulator and contribution";
    output Real y;
  algorithm
    y := fusedMultiplyAdd(pair[2], pair[2], pair[1]);
  end normSquare;

  function normRoot
    input Real square;
    output Real y;
  algorithm
    y := sqrt(square);
  end normRoot;

  function clipGradient
    input Real gradient, norm, limit, epsilon;
    output Real y;
  algorithm
    y := gradient * min(1.0, limit / (norm + epsilon));
  end clipGradient;

  function eluGradient "Derivative with respect to the input of an out-of-place ELU"
    input Real x, adjoint, alpha;
    output Real y;
  algorithm
    y := if x > 0 then adjoint else (adjoint * alpha) * exp(x);
  end eluGradient;

  function meanDivergence
    input Real sumKL;
    input Integer count;
    output Real divergence;
  algorithm
    divergence := sumKL * (1.0/count);
  end meanDivergence;

  function sampleAction "A standard normal draw scaled by the actor distribution"
    input Real channel[3] "Mean, standard deviation parameter, standard normal draw";
    output Real value;
  algorithm
    value := channel[1] + min(1e6, max(1e-6, channel[2])) * channel[3];
  end sampleAction;

  function environmentAction "Saturate only the command sent to the motor task"
    input Real draw;
    input Real limits[2];
    output Real command;
  algorithm
    command := min(limits[2], max(limits[1], draw));
  end environmentAction;

  function density "Log probability and KL(old || current) per independent action"
    input Real action, mean, scale, oldMean, oldScale;
    output Real y[2];
  protected
    Real sigma, dx, ratio, displacement;
  algorithm
    sigma := min(1e6, max(1e-6, scale));
    dx := action - mean;
    ratio := oldScale / sigma;
    displacement := (oldMean - mean) / sigma;
    y[1] := (-(dx*dx) / (2 * (sigma*sigma)) - log(sigma)) - 0.9189385332046727;
    y[2] := 0.5 * (((ratio*ratio + displacement*displacement) - 1) - log(ratio*ratio));
  end density;

  function surrogate "Adjoint of the summed log probability and the clipped policy objective"
    input Real logProbability, oldProbability, advantage;
    input Integer rows;
    output Real y[2];
  protected
    Real ratio, raw, bounded;
  algorithm
    ratio := exp(logProbability - oldProbability);
    raw := -advantage * ratio;
    bounded := -advantage * min(1.2, max(0.8, ratio));
    y[1] := if bounded > raw then 0 else (-advantage * (1.0/rows)) * ratio;
    y[2] := max(raw, bounded);
  end surrogate;

  function distributionGradient "Gaussian mean and scale slopes with entropy regularization"
    input Real action, mean, scale, adjoint;
    input Integer rows;
    output Real y[2];
  protected
    Real sigma, dx, denominator, varianceSlope, logSlope, entropySlope;
  algorithm
    sigma := min(1e6, max(1e-6, scale));
    denominator := 2 * (sigma*sigma);
    dx := action - mean;
    y[1] := -((-(adjoint / denominator)) * (2 * dx));
    varianceSlope := (-(adjoint) * ((-(dx*dx) / denominator) / denominator)) * 2;
    logSlope := -adjoint / sigma;
    entropySlope := (-0.01 * (1.0/rows)) / sigma;
    y[2] := if scale < 1e-6 or scale > 1e6 then 0 else
      (entropySlope + logSlope) + varianceSlope * (2 * sigma);
  end distributionGradient;

  function valueGradient "Squared value loss with clipping and equal subgradients at a tie"
    input Real value, oldValue, target;
    input Integer rows;
    output Real y;
  protected
    Real delta, raw, bounded, raw2, bounded2, weight, left, right;
  algorithm
    delta := value - oldValue;
    raw := value - target;
    bounded := oldValue + min(0.2, max(-0.2, delta)) - target;
    raw2 := raw*raw;
    bounded2 := bounded*bounded;
    weight := (if raw2 == bounded2 then 0.5 else 1.0) / rows;
    left := if raw2 < bounded2 then 0 else weight * (2 * raw);
    right := if bounded2 < raw2 or abs(delta) > 0.2 then 0 else weight * (2 * bounded);
    y := left + right;
  end valueGradient;

  function adam "One parameter, with the current step's bias corrections"
    input Real parameterValue, gradient, first, second, stepSize, rootCorrection;
    output Real next[3];
  algorithm
    next[1] := fusedMultiplyAdd(0.1, gradient - first, first);
    next[2] := fusedMultiplyAdd(0.001, gradient * gradient, 0.999 * second);
    next[3] := fusedMultiplyAdd(stepSize, next[1] / (sqrt(next[2])/rootCorrection + 1e-8), parameterValue);
  end adam;

  parameter Integer actionCount = 29 annotation(Evaluate=false);
  input Real x = 0, y = 0, z = 1, a = 0, b = 1, c = 1;
  input Integer rows = 24;
  output Real action, applied, total, square, norm, clipped, adjoint, valueSlope, divergence;
  output Real channel[2], policy[2], slopes[2], next[3];
protected
  Clock minibatch = Clock(1,50);
equation
  when minibatch then
    divergence = meanDivergence(sample(x),sample(rows));
    action = sampleAction({sample(x), sample(z), sample(y)});
    applied = environmentAction(action, {-1.0,1.0});
    total = add(sample(x),sample(y));
    square = normSquare({sample(x),sample(y)});
    norm = normRoot(sample(x));
    clipped = clipGradient(sample(x),sample(y),1.0,1e-6);
    adjoint = eluGradient(sample(x),sample(y),1.0);
    channel = density(sample(x),sample(y),sample(z),sample(a),sample(b));
    policy = surrogate(sample(x),sample(y),sample(z),sample(rows));
    slopes = distributionGradient(sample(x),sample(y),sample(z),sample(a),sample(rows));
    valueSlope = valueGradient(sample(x),sample(y),sample(z),sample(rows));
    next = adam(sample(x), sample(y), sample(z), sample(a), sample(b), sample(c));
  end when;
end MjlabGradient;
