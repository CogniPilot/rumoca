// SPDX-License-Identifier: Apache-2.0
// Sparse Hessian arithmetic adapted from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
model Agibot089LiveHessian "Sparse Newton matrix arithmetic on resident solver buffers"
  import Rumoca.Benchmarks.MuJoCo.Warp.SparseHessian;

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

  input Real inertia = 1, friction = 0;
  input Boolean upper = true, padded = false, diagonal = true, quadraticFriction = false;
  input Real leftValue = 0, rightValue = 0, weight = 0, sumSoFar = 0;
  input Boolean active = false;
  output Real initialEntry = initializeEntry(inertia, friction, upper, padded, diagonal, quadraticFriction);
  output Real groupedEntry = SparseHessian.quadraticMember(leftValue, rightValue, weight, sumSoFar);
  output Real updated = updatedEntry(leftValue, rightValue, weight, active);
end Agibot089LiveHessian;
