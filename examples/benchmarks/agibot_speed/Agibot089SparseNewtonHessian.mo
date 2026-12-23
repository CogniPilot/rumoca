// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
model Agibot089SparseNewtonHessian "One deterministic upper Hessian entry of the SONIC 089 robot"
  import Rumoca.Benchmarks.MuJoCo.Warp.BinnedSum;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  constant Integer capacity = 40 "Overlapping groups per captured upper entry";
  constant Integer members = 4 "Pyramidal or equality rows per captured group";
  input Real inertia = 0;
  input Real diagonalFriction = 0;
  input Integer groups = 0;
  input Real left[capacity, members] = zeros(capacity, members);
  input Real right[capacity, members] = zeros(capacity, members);
  input Real weight[capacity, members] = zeros(capacity, members);
  input Integer quadraticRows[capacity] = fill(0, capacity);
  output Real value;
protected
  Clock tick = Clock(1, 200);

  function assemble
    input Real inertia, diagonalFriction, left[capacity, members], right[capacity, members], weight[capacity, members];
    input Integer groups, quadraticRows[capacity];
    output Real entry;
  protected
    Real contributions[capacity], term;
    Integer count;
  algorithm
    entry := if diagonalFriction <> 0 then inertia + diagonalFriction else inertia;
    count := 0;
    contributions := zeros(capacity);
    for group in 1:capacity loop
      if group > groups then
        break;
      end if;
      term := 0;
      for member in 1:members loop
        if member > quadraticRows[group] then
          break;
        end if;
        term := fusedMultiplyAdd(left[group, member]*weight[group, member], right[group, member], term);
      end for;
      if term <> 0 then
        count := count + 1;
        contributions[count] := term;
      end if;
    end for;
    if count > 0 then
      entry := entry + BinnedSum.sum(contributions, count);
    end if;
  end assemble;
equation
  when tick then
    value = assemble(sample(inertia), sample(diagonalFriction), sample(left), sample(right), sample(weight),
      sample(groups), sample(quadraticRows));
  end when;
end Agibot089SparseNewtonHessian;
