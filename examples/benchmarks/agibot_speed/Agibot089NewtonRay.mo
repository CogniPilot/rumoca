// SPDX-License-Identifier: Apache-2.0
// Ordered products follow MuJoCo Warp 4.1.0, solver.py and support.py.
// Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
model Agibot089NewtonRay "Binary32 accumulation for sparse Newton products and the initial residual"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  input Real coefficient = 0, direction = 0, accumulated = 0;
  input Real trace = 0, diagonalMass = 0, reference = 0;
protected
  function accumulate
    input Real a, x, total;
    output Real value;
  algorithm
    value := Rumoca.MathUtilities.fusedMultiplyAdd(a, x, total);
  end accumulate;

  function subtractReference "Finish sparseJacobianResidual after the last ordered FMA"
    input Real product, aref;
    output Real residual;
  algorithm
    residual := product - aref;
  end subtractReference;

public
  output Real next = accumulate(coefficient, direction, accumulated);
  output Real nextTrace = Arithmetic.addInertiaDiagonal(trace, diagonalMass);
  output Real scale = Arithmetic.inverseInertiaTrace(trace);
  output Real residual = subtractReference(accumulated, reference);
end Agibot089NewtonRay;
