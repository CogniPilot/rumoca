// SPDX-License-Identifier: Apache-2.0
// Sparse Hessian arithmetic adapted from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089LiveHessian "Sparse Newton matrix arithmetic on resident solver buffers"
  import Rumoca.Benchmarks.MuJoCo.Warp.SparseHessian;
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;
  parameter Integer quadraticState = ConstraintState.Quadratic annotation(Evaluate=false);

  function initializeEntry
    input Real inertia, friction;
    input Boolean upper, padded, diagonal, quadraticFriction;
    output Real value;
  algorithm
    if not upper then
      value := 0;
    elseif padded then
      value := if diagonal then 1 else 0;
    else
      value := if quadraticFriction then inertia + friction else inertia;
    end if;
  end initializeEntry;

  function updatedEntry
    input Real left, right, weight;
    input Boolean quadratic;
    output Real value;
  algorithm
    value := (if quadratic then weight else -weight)*left*right;
  end updatedEntry;

  function triangularPair "Map a group's triangular entry to zero-based support coordinates"
    input Integer entry(min = 0, max = 1890);
    output Integer row, column;
  algorithm
    column := integer((sqrt(8.0*entry + 1.0) - 1.0)*0.5);
    row := entry - div(column*(column + 1), 2);
  end triangularPair;

  input Real inertia = 1, friction = 0;
  input Boolean upper = true, padded = false, diagonal = true, quadraticFriction = false;
  input Real leftValue = 0, rightValue = 0, weight = 0, sumSoFar = 0;
  input Boolean active = false;
  input Integer entry = 0;
  output Real initialEntry = initializeEntry(inertia, friction, upper, padded, diagonal, quadraticFriction);
  output Real groupedEntry = SparseHessian.quadraticMember(leftValue, rightValue, weight, sumSoFar);
  output Real updated = updatedEntry(leftValue, rightValue, weight, active);
  output Integer row, column;
equation
  (row, column) = triangularPair(entry);
end Agibot089LiveHessian;
