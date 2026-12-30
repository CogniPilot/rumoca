// SPDX-License-Identifier: Apache-2.0
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
// Adapted from MuJoCo Warp 3.8.1, mujoco_warp/_src/smooth.py,
// _qLD_acc, _qLDiag_div, _solve_LD_sparse_fused.
within;
model BacklashInertia "Level-scheduled sparse L' D L for the Velocity2 teacher"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Geometry = Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;
  function multiplier "Divide directly before the pivot row is overwritten"
    input Real coefficient, pivot;
    output Real lower;
  algorithm
    lower := coefficient / pivot;
  end multiplier;

  function correction "Round the contribution before scattering to the shared ancestor"
    input Real terms[2];
    output Real increment;
  algorithm
    increment := -(terms[1]*terms[2]);
  end correction;

  function scale "Diagonal substitution after the upward sweep"
    input Real inverse, accumulated;
    output Real scaled;
  algorithm
    scaled := inverse * accumulated;
  end scale;

  // MuJoCo Warp 3.8.1 io.py, _compute_body_jac_row, _compute_body_A_diag_entry,
  // _finalize_body_invweight0, _finalize_dof_invweight0 and _compute_actuator_acc0.
  function pointColumn "Translational rows precede rotational rows"
    input Real axis[6], point[3], center[3];
    output Real column[6];
  algorithm
    column[1:3] := axis[4:6] + Geometry.crossProduct(axis[1:3], point - center);
    column[4:6] := axis[1:3];
  end pointColumn;

  function accumulate "Inertia at a point or squared response to unit actuation"
    input Real terms[2], sumSoFar;
    output Real value;
  algorithm
    value := fusedMultiplyAdd(terms[1],terms[2],sumSoFar);
  end accumulate;

  function axisMean
    input Real diagonal[3];
    output Real value;
  algorithm
    value := (1.0/3.0)*((diagonal[1]+diagonal[2])+diagonal[3]);
  end axisMean;

  input Real pivot = 1, coefficient = 0, columnEntry = 0, accumulated = 0;
  output Real lower = multiplier(coefficient,pivot);
  output Real inverse = multiplier(1,pivot);
  output Real change = correction({lower,columnEntry});
  output Real scaled = scale(inverse,accumulated);
  input Real axis[6] = zeros(6), point[3] = zeros(3), center[3] = zeros(3);
  output Real column[6] = pointColumn(axis,point,center);
  output Real dotTerm = accumulate({coefficient,columnEntry},accumulated);
  output Real meanWeight = axisMean(point);
end BacklashInertia;
