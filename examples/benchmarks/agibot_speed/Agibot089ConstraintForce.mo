// SPDX-License-Identifier: Apache-2.0
// Scalar constraint classification from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
model Agibot089ConstraintForce "Force and state for a scalar sparse constraint row"
  import Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;

  function evaluate
    input Real residual, inverseRegularization, frictionLoss;
    input Boolean equalityRow, frictionRow;
    output Real result[2] "Force and constraint region code";
  protected
    Real force;
    Integer state;
  algorithm
    (force, state) := NewtonArithmetic.scalarConstraint(residual, inverseRegularization, frictionLoss,
      equalityRow, frictionRow);
    result := {force, state};
  end evaluate;

  input Real residual = 0, inverseRegularization = 1, frictionLoss = 0;
  input Boolean equalityRow = false, frictionRow = false;
  output Real result[2] = evaluate(residual, inverseRegularization, frictionLoss, equalityRow, frictionRow);
end Agibot089ConstraintForce;
