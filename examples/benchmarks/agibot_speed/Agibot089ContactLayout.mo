// SPDX-License-Identifier: Apache-2.0
// Sparse rigid-contact bounds derived from MuJoCo Warp 4.1.0, constraint.py.
// Copyright 2025 The Newton Developers.
model Agibot089ContactLayout "Row and nonzero counts for a SONIC 089 rigid contact"
  function evaluate
    input Integer parent[61] "Zero-based DOF parents, or -1";
    input Integer first1, first2, dimension;
    input Real distance, margin;
    input Boolean eligible;
    output Integer layout[2];
  protected
    Integer a, b, dof;
  algorithm
    layout := {0, 0};
    if eligible and distance - margin < 0 then
      layout[1] := if dimension == 1 then 1 else 2*(dimension - 1);
      a := first1;
      b := first2;
      for i in 1:61 loop
        if a == b or max(a, b) < 0 then
          break;
        end if;
        dof := max(a, b);
        if a == dof then
          a := parent[a + 1];
        end if;
        if b == dof then
          b := parent[b + 1];
        end if;
        layout[2] := layout[2] + 1;
      end for;
    end if;
  end evaluate;

  input Integer parent[61] = fill(-1, 61);
  input Integer first1 = -1, first2 = -1, dimension = 3;
  input Real distance = 0, margin = 0;
  input Boolean eligible = false;
  output Integer layout[2];
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    layout = evaluate(sample(parent), sample(first1), sample(first2), sample(dimension), sample(distance),
      sample(margin), sample(eligible));
  end when;
end Agibot089ContactLayout;
