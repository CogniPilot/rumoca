// SPDX-License-Identifier: Apache-2.0
// CUDA line search equations adapted from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
model Agibot089LineSearch "Live tile arithmetic for the SONIC 089 pyramidal Newton line search"
  import Cuda = Rumoca.Benchmarks.MuJoCo.Warp.Cuda;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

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

  function smoothQuadratic
    input Real massAcceleration, smoothForce, direction, massDirection;
    input Real sumSoFar[2];
    output Real value[2];
  algorithm
    value := {fusedMultiplyAdd(direction, massAcceleration - smoothForce, sumSoFar[1]),
      fusedMultiplyAdd(0.5*direction, massDirection, sumSoFar[2])};
  end smoothQuadratic;

  function equalityQuadratic
    input Real residual, direction, weight;
    input Real sumSoFar[2];
    output Real value[2];
  protected
    Real weightedDirection;
  algorithm
    weightedDirection := direction*weight;
    value := {fusedMultiplyAdd(weightedDirection, residual, sumSoFar[1]),
      fusedMultiplyAdd(0.5*direction, weightedDirection, sumSoFar[2])};
  end equalityQuadratic;

  function smoothPoint
    input Real gauss[2], alpha;
    output Real value[3];
  protected
    Real weightedAlpha;
  algorithm
    weightedAlpha := alpha*gauss[2];
    value := {fusedMultiplyAdd(gauss[1], alpha, alpha*weightedAlpha) + 0,
      fusedMultiplyAdd(2, weightedAlpha, gauss[1]), 2*gauss[2]};
  end smoothPoint;

  function firstTrial
    input Real gauss[2], point[3], costAtZero, scale, decrement, searchSquared, inertia, tolerance, lineTolerance;
    output Real value[7] "Origin slope and curvature, acceptance, floor, chosen step, improvement, stop flag";
  protected
    constant Real noiseEpsilon = 8*1.1920928955078125e-7;
    Real slope, curvature, magnitude, noise, acceptance, floor;
    Boolean alreadyMinimum, accepted;
  algorithm
    slope := -Cuda.divide(decrement, if scale <> 0 then scale else 1e-15);
    curvature := Cuda.divide(decrement, if scale*scale <> 0 then scale*scale else 1e-15);
    magnitude := Cuda.squareRoot(2*max(costAtZero, 0)*max(fusedMultiplyAdd(-2, gauss[2], curvature), 0))
      + abs(gauss[1]);
    noise := noiseEpsilon*magnitude;
    acceptance := max(Cuda.divide(tolerance*lineTolerance*Cuda.squareRoot(searchSquared), inertia), noise);
    floor := noiseEpsilon*max(1, Cuda.divide(magnitude, if curvature <> 0 then curvature else 1e-15));
    alreadyMinimum := abs(slope) < noise;
    accepted := not alreadyMinimum and abs(point[2]) < acceptance and point[1] < 0;
    value := {slope, curvature, acceptance, floor, if accepted then scale else 0,
      if accepted then -point[1] else 0, if alreadyMinimum or accepted then 1 else 0};
  end firstTrial;

  function rayProduct
    input Real alpha, direction;
    output Real value;
  algorithm
    // One rounding for the product, even under contraction of the bracket step.
    value := fusedMultiplyAdd(alpha, direction, -0.0);
  end rayProduct;

  function advanceValue
    input Real alpha, direction, current;
    output Real value[1];
  algorithm
    value := {current + rayProduct(alpha, direction)};
  end advanceValue;

  input Real massAcceleration = 0, smoothForce = 0, direction = 0, massDirection = 0;
  input Real residual = 0, weight = 1, frictionLoss = 0, alpha = 0;
  input Boolean friction = false, bracket = false;
  input Real sums[2] = zeros(2), gauss[2] = zeros(2), point[3] = zeros(3);
  input Real left[4] = zeros(4), right[4] = zeros(4), trial[3] = zeros(3), points[3, 3] = zeros(3, 3);
  input Real costAtZero = 0, scale = 1, decrement = 0, searchSquared = 0, inertia = 1;
  input Real tolerance = 1e-8, lineTolerance = 0.01, priorAlpha = 0, priorImprovement = 0;

  output Real smooth[2], equality[2], row[4], quadratic[3], decision[7], trialAlpha[3], updated[11], advanced;
  output Real rowTrials[3, 3];
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    smooth = smoothQuadratic(sample(massAcceleration), sample(smoothForce), sample(direction), sample(massDirection),
      sample(sums));
    equality = equalityQuadratic(sample(residual), sample(direction), sample(weight), sample(sums));
    row = Search.pyramidalPoint(sample(residual), sample(direction), sample(weight), sample(frictionLoss),
      sample(alpha), sample(friction), sample(bracket));
    rowTrials = Search.pyramidalTrials(sample(residual), sample(direction), sample(weight), sample(frictionLoss),
      sample(trial), sample(friction));
    quadratic = smoothPoint(sample(gauss), sample(alpha));
    decision = firstTrial(sample(gauss), sample(point), sample(costAtZero), sample(scale), sample(decrement),
      sample(searchSquared), sample(inertia), sample(tolerance), sample(lineTolerance));
    trialAlpha = Search.nextTrials(sample(left), sample(right));
    updated = Search.advanceBracket(sample(left), sample(right), sample(trial), sample(points), sample(tolerance),
      sample(priorAlpha), sample(priorImprovement));
    advanced = sum(advanceValue(sample(alpha), sample(direction), sample(residual)));
  end when;
end Agibot089LineSearch;
