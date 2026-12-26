// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within;
model MjlabPolicy "Per-channel operators of the normalized MJLab actor and critic"
  function normalize
    input Real x, mean, deviation;
    output Real y;
  algorithm
    y := (x - mean) / (deviation + 0.01);
  end normalize;

  function exponentialMinusOne "Evaluated with expm1 in the policy target"
    input Real x;
    output Real y;
  algorithm
    y := exp(x) - 1;
  end exponentialMinusOne;

  function elu
    input Real x, negative;
    output Real y;
  algorithm
    y := if x > 0 then x else negative;
  end elu;

  function affine "One output channel of a dense layer"
    input Real x[:], row[size(x,1)], bias;
    output Real y;
  algorithm
    y := row * x + bias;
  end affine;

  parameter Integer observationWidth(min=1) = 32 annotation(Evaluate=true);
  input Real x = 0, mean = 0, deviation = 1, bias = 0;
  input Real observation[observationWidth] = zeros(observationWidth);
  input Real observationRow[observationWidth] = zeros(observationWidth);
  input Real first[512] = zeros(512), firstRow[512] = zeros(512);
  input Real second[256] = zeros(256), secondRow[256] = zeros(256);
  input Real third[128] = zeros(128), thirdRow[128] = zeros(128);
  output Real normalized, activation, projection[4];
protected
  Clock decision = Clock(1, 50);
equation
  when decision then
    normalized = normalize(sample(x), sample(mean), sample(deviation));
    activation = elu(sample(x), exponentialMinusOne(sample(x)));
    projection[1] = affine(sample(observation), sample(observationRow), sample(bias));
    projection[2] = affine(sample(first), sample(firstRow), sample(bias));
    projection[3] = affine(sample(second), sample(secondRow), sample(bias));
    projection[4] = affine(sample(third), sample(thirdRow), sample(bias));
  end when;
end MjlabPolicy;
