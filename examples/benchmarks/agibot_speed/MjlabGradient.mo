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
    input Integer versionCode;
    output Real draw[2] "Action and standard deviation used by the behavior policy";
  algorithm
    // RSL-RL 5.5.2 GaussianDistribution.params stores the clamped scale for the next KL.
    draw[2] := if versionCode == 50001 then channel[2] else min(1e6, max(1e-6, channel[2]));
    draw[1] := channel[1] + draw[2] * channel[3];
  end sampleAction;

  function environmentAction "Saturate only the command sent to the motor task"
    input Real draw;
    input Real limits[2];
    output Real command;
  algorithm
    command := min(limits[2], max(limits[1], draw));
  end environmentAction;

  function density "Log probability, KL(old || current) and entropy per independent action"
    input Real action, mean, scale, oldMean, oldScale;
    input Integer versionCode;
    output Real y[3];
  protected
    Real sigma, dx, ratio, displacement;
  algorithm
    sigma := if versionCode == 50001 then scale else min(1e6, max(1e-6, scale));
    dx := action - mean;
    ratio := oldScale / sigma;
    displacement := (oldMean - mean) / sigma;
    y[1] := (-(dx*dx) / (2 * (sigma*sigma)) - log(sigma)) - 0.9189385332046727;
    y[2] := 0.5 * (((ratio*ratio + displacement*displacement) - 1) - log(ratio*ratio));
    // PyTorch Normal.entropy rounds the scalar 0.5 + 0.5 * log(2*pi) once.
    y[3] := 1.4189385332046727 + log(sigma);
  end density;

  function surrogate "Adjoint of the summed log probability and the clipped policy objective"
    input Real logProbability, oldProbability, advantage;
    input Integer rows, versionCode;
    output Real y[2];
  protected
    Real ratio, raw, bounded;
  algorithm
    ratio := exp(logProbability - oldProbability);
    raw := -advantage * ratio;
    bounded := -advantage * min(1.2, max(0.8, ratio));
    // PyTorch 2.9.1 includes both endpoints in the clamp derivative.
    // For the 2.14 deployment only the unclipped branch contributes there.
    y[1] := if bounded > raw then 0 else if bounded == raw and
      (ratio < 0.8 or ratio > 1.2 or (versionCode <> 50001 and
      (ratio == 0.8 or ratio == 1.2))) then (-advantage * (0.5/rows)) * ratio
      else (-advantage * (1.0/rows)) * ratio;
    y[2] := max(raw, bounded);
  end surrogate;

  function distributionGradient "Gaussian mean and scale slopes with entropy regularization"
    input Real action, mean, scale, adjoint;
    input Integer rows, versionCode;
    output Real y[2];
  protected
    Real sigma, dx, denominator, varianceSlope, logSlope, entropySlope;
  algorithm
    sigma := if versionCode == 50001 then scale else min(1e6, max(1e-6, scale));
    denominator := 2 * (sigma*sigma);
    dx := action - mean;
    y[1] := -((-(adjoint / denominator)) * (2 * dx));
    varianceSlope := (-(adjoint) * ((-(dx*dx) / denominator) / denominator)) * 2;
    logSlope := -adjoint / sigma;
    entropySlope := (-0.01 * (1.0/rows)) / sigma;
    y[2] := if versionCode <> 50001 and (scale <= 1e-6 or scale >= 1e6) then 0 else
      (entropySlope + logSlope) + varianceSlope * (2 * sigma);
  end distributionGradient;

  function valueGradient "Squared value loss with clipping and equal subgradients at a tie"
    input Real prediction[3] "Current value, old value and return target";
    input Integer rows, versionCode;
    output Real y[2] "Value gradient and clipped loss";
  protected
    Real delta, raw, bounded, raw2, bounded2, weight, left, right;
  algorithm
    delta := prediction[1] - prediction[2];
    raw := prediction[1] - prediction[3];
    bounded := prediction[2] + min(0.2, max(-0.2, delta)) - prediction[3];
    raw2 := raw*raw;
    bounded2 := bounded*bounded;
    weight := (if raw2 == bounded2 then 0.5 else 1.0) / rows;
    left := if raw2 < bounded2 then 0 else weight * (2 * raw);
    right := if bounded2 < raw2 or abs(delta) > 0.2 or
      (versionCode <> 50001 and abs(delta) == 0.2) then 0 else weight * (2 * bounded);
    y[1] := left + right;
    y[2] := max(raw2, bounded2);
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
  parameter Integer rslVersion = 50502 "RSL-RL 5.0.1 with Torch 2.9.1 or 5.5.2 with Torch 2.14" annotation(Evaluate=false);
  input Real x = 0, y = 0, z = 1, a = 0, b = 1, c = 1;
  input Integer rows = 24;
  output Real action, applied, total, square, norm, clipped, adjoint, valueSlope, divergence;
  output Real draw[2], channel[3], policy[2], slopes[2], valueResult[2], next[3];
protected
  Clock minibatch = Clock(1,50);
equation
  when minibatch then
    divergence = meanDivergence(sample(x),sample(rows));
    draw = sampleAction({sample(x), sample(z), sample(y)}, rslVersion);
    action = draw[1];
    applied = environmentAction(action, {-1.0,1.0});
    total = add(sample(x),sample(y));
    square = normSquare({sample(x),sample(y)});
    norm = normRoot(sample(x));
    clipped = clipGradient(sample(x),sample(y),1.0,1e-6);
    adjoint = eluGradient(sample(x),sample(y),1.0);
    channel = density(sample(x),sample(y),sample(z),sample(a),sample(b),rslVersion);
    policy = surrogate(sample(x),sample(y),sample(z),sample(rows),rslVersion);
    slopes = distributionGradient(sample(x),sample(y),sample(z),sample(a),sample(rows),rslVersion);
    valueResult = valueGradient({sample(x),sample(y),sample(z)},sample(rows),rslVersion);
    valueSlope = valueResult[1];
    next = adam(sample(x), sample(y), sample(z), sample(a), sample(b), sample(c));
  end when;
end MjlabGradient;
