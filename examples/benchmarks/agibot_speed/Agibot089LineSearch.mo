// SPDX-License-Identifier: Apache-2.0
// CUDA line search equations adapted from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089LineSearch "Live tile arithmetic for the SONIC 089 pyramidal Newton line search"
  import Cuda = Rumoca.Benchmarks.MuJoCo.Warp.Cuda;
  import Line = Rumoca.Benchmarks.MuJoCo.Warp.NewtonLine;

  function bracketStep
    input Real base, numerator, denominator;
    output Real difference;
  algorithm
    difference := base - numerator/denominator;
  end bracketStep;

  package Search
    extends Rumoca.Benchmarks.MuJoCo.Warp.LineSearch(
      redeclare function divide = Cuda.divide,
      redeclare function squareRoot = Cuda.squareRoot,
      redeclare function subtractQuotient = bracketStep);
  end Search;

  input Real massAcceleration = 0, smoothForce = 0, direction = 0, massDirection = 0;
  input Real residual = 0, weight = 1, frictionLoss = 0, alpha = 0;
  input Boolean friction = false, bracket = false;
  input Real sums[2] = zeros(2), gauss[2] = zeros(2), point[3] = zeros(3);
  input Real left[4] = zeros(4), right[4] = zeros(4), trial[3] = zeros(3), points[3, 3] = zeros(3, 3);
  input Real costAtZero = 0, scale = 1, decrement = 0, searchSquared = 0, inertia = 1;
  input Real tolerance = 1e-8, lineTolerance = 0.01, priorAlpha = 0, priorImprovement = 0;

  output Real smooth[2], equality[2], row[4], quadratic[3], decision[7], trialAlpha[3], updated[11], advanced;
  output Real rowTrials[3, 3];
  output Real tileSum;
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    smooth = Line.smoothQuadratic(sample(massAcceleration), sample(smoothForce), sample(direction), sample(massDirection),
      sample(sums));
    equality = Line.equalityQuadratic(sample(residual), sample(direction), sample(weight), sample(sums));
    row = Search.pyramidalPoint(sample(residual), sample(direction), sample(weight), sample(frictionLoss),
      sample(alpha), sample(friction), sample(bracket));
    rowTrials = Search.pyramidalTrials(sample(residual), sample(direction), sample(weight), sample(frictionLoss),
      sample(trial), sample(friction));
    quadratic = Line.smoothPoint(sample(gauss), sample(alpha));
    decision = Line.firstTrial(sample(gauss), sample(point), sample(costAtZero), sample(scale), sample(decrement),
      sample(searchSquared), sample(inertia), sample(tolerance), sample(lineTolerance));
    trialAlpha = Search.nextTrials(sample(left), sample(right));
    updated = Search.advanceBracket(sample(left), sample(right), sample(trial), sample(points), sample(tolerance),
      sample(priorAlpha), sample(priorImprovement));
    advanced = sum(Line.advanceValue(sample(alpha), sample(direction), sample(residual)));
    tileSum = Line.addTileComponent(sample(priorAlpha), sample(priorImprovement));
  end when;
end Agibot089LineSearch;
