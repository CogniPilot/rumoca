// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from the split solver in NablaEngine, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/step.py
within Rumoca.MultiBodyLie;
package PyramidSteps "Point operations for tiled unilateral solves"
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;

  function combine "Addition and subtraction of one pair"
    input Real x[2];
    output Real y[2];
  algorithm
    y := {x[1]+x[2],x[1]-x[2]};
  end combine;

  function scale "One rounded product"
    input Real x[2];
    output Real y[1];
  algorithm
    y[1] := x[1]*x[2];
  end scale;

  function accumulate "Add or subtract a product with one rounding"
    input Real x[3];
    output Real y[2];
  algorithm
    y := {fma(x[1],x[2],x[3]),fma(-x[1],x[2],x[3])};
  end accumulate;

  function reciprocal "When reusing a factor the reciprocal must be computed from its rounded diagonal"
    input Real x[1];
    output Real y[1];
  algorithm
    y[1] := 1/x[1];
  end reciprocal;

  function pivot "Return the factor diagonal and the refined inverse"
    replaceable function inverseRoot = Rumoca.LinearAlgebra.ColumnCholesky.inverseSquareRoot;
    input Real x[1];
    output Real y[2];
  protected
    Real diagonal, s;
  algorithm
    diagonal := max(1e-30,x[1]);
    s := inverseRoot(diagonal);
    y[2] := s*fma(-0.5*diagonal*s,s,1.5);
    y[1] := diagonal*y[2];
  end pivot;

  function project "Normal, two tangential velocities and friction to the four edge velocities"
    input Real x[4];
    output Real y[4];
  algorithm
    y := {fma(x[4],x[2],x[1]),fma(-x[4],x[2],x[1]),
          fma(x[4],x[3],x[1]),fma(-x[4],x[3],x[1])};
  end project;

  function pullback "Four edge forces and friction to normal and tangential forces"
    input Real x[5];
    output Real y[3];
  algorithm
    y := {x[1]+x[2]+x[3]+x[4],x[5]*(x[1]-x[2]),x[5]*(x[3]-x[4])};
  end pullback;

  function transposeTerm "One column of the three-axis transpose product"
    input Real x[6];
    output Real y[1];
  algorithm
    y[1] := fma(x[3],x[6],fma(x[1],x[4],x[2]*x[5]));
  end transposeTerm;

  function curvature "Four active weights and friction to the five independent Hessian entries"
    input Real x[5];
    output Real y[5];
  algorithm
    y := {x[1]+x[2]+x[3]+x[4],x[5]*(x[1]-x[2]),x[5]*x[5]*(x[1]+x[2]),
          x[5]*(x[3]-x[4]),x[5]*x[5]*(x[3]+x[4])};
  end curvature;

  function applyCurvature "Apply the symmetric block to one contact column"
    input Real x[8];
    output Real y[3];
  algorithm
    y := {fma(x[4],x[8],fma(x[1],x[6],x[2]*x[7])),
          fma(x[2],x[6],x[3]*x[7]),fma(x[4],x[6],x[5]*x[8])};
  end applyCurvature;

  function rankUpdate "Add one projected column to the contact group sum"
    input Real x[7];
    output Real y[1];
  algorithm
    y[1] := fma(x[3],x[6],fma(x[2],x[5],fma(x[1],x[4],x[7])));
  end rankUpdate;

  function loss "Accumulate the free objective using Ma, force, acceleration and free acceleration"
    input Real x[5];
    output Real y[1];
  algorithm
    y[1] := fma(0.5*(x[1]-x[2]),x[3]-x[4],x[5]);
  end loss;

  function penalty "Weight, residual and partial cost to cost, row force and active weight"
    input Real x[3];
    output Real y[3];
  algorithm
    y := if x[2] < 0 then {x[3]+0.5*x[1]*x[2]*x[2],-x[1]*x[2],x[1]}
         else {x[3],0,0};
  end penalty;

  function ray "Line coordinate, projected direction, residual, weight and derivative sums"
    input Real x[6];
    output Real y[3];
  protected
    Real r;
  algorithm
    r := fma(x[1],x[2],x[3]);
    y := if r < 0 then {fma(x[4]*r,x[2],x[5]),fma(x[4]*x[2],x[2],x[6]),1}
         else {x[5],x[6],0};
  end ray;

  function bracket "Line search state, free and constrained derivatives, first-step flag"
    input Real x[10];
    output Real y[6];
  protected
    Real slope, second, trial, alpha, lower, upper, initialSlope;
    Boolean newton, done;
  algorithm
    alpha := x[1];
    lower := x[2];
    upper := x[3];
    slope := fma(alpha,x[6],x[7]+x[5]);
    second := x[8]+x[6];
    initialSlope := if x[9] > 0 then slope else x[4];
    done := x[10] > 0 or initialSlope >= 0 or abs(slope) <= 1e-7*abs(initialSlope);
    newton := false;
    if not done then
      if slope < 0 then
        lower := alpha;
      else
        upper := alpha;
      end if;
      trial := alpha-slope/second;
      newton := lower < trial and trial < upper;
      alpha := if newton then trial else if upper < 1e29 then
        0.5*(lower+upper) else 2*max(alpha,1e-6);
    end if;
    y := {alpha,lower,upper,initialSlope,if newton then 1.0 else 0.0,if done then 1.0 else 0.0};
  end bracket;

  function converged "Previous and trial costs, squared gradient norm, scale and tolerance"
    input Real x[5];
    output Real y[2];
  algorithm
    y := {x[2], if x[4]*(x[1]-x[2]) < x[5] or x[4]*sqrt(x[3]) < x[5] then 1.0 else 0.0};
  end converged;
end PyramidSteps;
