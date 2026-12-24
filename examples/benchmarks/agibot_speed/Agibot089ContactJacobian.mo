// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo Warp 4.1.0, constraint.py.
// Copyright 2025 The Newton Developers.
model Agibot089ContactJacobian "One sparse DOF's contribution to the rigid contact rows"
  import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function project
    input Real direction[3], linear[3];
    output Real coefficient;
  algorithm
    coefficient := fusedMultiplyAdd(direction[3], linear[3],
      fusedMultiplyAdd(direction[2], linear[2], fusedMultiplyAdd(direction[1], linear[1], 0.0)));
  end project;

  function evaluate
    input Real axis[6], point[3], center[3], frame[3, 3], friction[2], previous[4], speed;
    input Boolean negativeSide, pyramidal;
    output Real rows[8] "Four Jacobian entries followed by four lane accumulators";
  protected
    Real linear[3], normal, tangent, coefficient;
  algorithm
    linear := axis[4:6] + SpatialGeometry.crossProduct(axis[1:3], point - center);
    if negativeSide then
      linear := -linear;
    end if;
    normal := project(frame[1, :], linear);
    rows := zeros(8);
    rows[5:8] := previous;
    for r in 1:4 loop
      if pyramidal or r == 1 then
        coefficient := normal;
        if pyramidal then
          tangent := project(frame[2 + div(r - 1, 2), :], linear);
          coefficient := fusedMultiplyAdd(if mod(r, 2) == 1 then tangent else -tangent,
            friction[1 + div(r - 1, 2)], normal);
        end if;
        rows[r] := coefficient;
        rows[r + 4] := fusedMultiplyAdd(coefficient, speed, previous[r]);
      end if;
    end for;
  end evaluate;

  input Real axis[6] = zeros(6);
  input Real point[3] = zeros(3), center[3] = zeros(3), frame[3, 3] = identity(3);
  input Real friction[2] = ones(2), previous[4] = zeros(4), speed = 0;
  input Boolean negativeSide = false, pyramidal = true;
  output Real rows[8] = evaluate(axis, point, center, frame, friction, previous, speed, negativeSide, pyramidal);
end Agibot089ContactJacobian;
