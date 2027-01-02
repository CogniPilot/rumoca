// SPDX-License-Identifier: Apache-2.0
// CUDA line search equations adapted from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Benchmarks.MuJoCo.Warp;
package NewtonLine "Per-lane pyramidal Newton line search arithmetic"
  import Cuda = Rumoca.Benchmarks.MuJoCo.Warp.Cuda;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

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

  function addTileComponent
    input Real localValue, neighbor;
    output Real value;
  algorithm
    value := localValue + neighbor;
  end addTileComponent;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.NewtonLine.equalityQuadratic\">equalityQuadratic</a>
accumulates the linear and quadratic coefficients of the cost change along a trial
direction. For residual 2, direction 1, weight 4 and zero initial sums, the result is
<code>{8,2}</code>.</p>
<p><a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.NewtonLine.smoothPoint\">smoothPoint</a>
evaluates those coefficients at a step length and returns the cost change, slope and
curvature. At length 1 the example gives <code>{10,12,4}</code>.</p>
</html>"));
end NewtonLine;
