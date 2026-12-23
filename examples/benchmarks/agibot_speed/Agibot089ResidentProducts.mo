// SPDX-License-Identifier: Apache-2.0
// Product accumulation follows MuJoCo Warp 4.1.0, solver.py and support.py.
// Copyright 2025 The Newton Developers.
model Agibot089ResidentProducts "Sparse inertia and constraint products for SONIC 089"
  function jacobianResult
    input Real accumulated, reference;
    input Boolean subtractReference;
    output Real product;
  algorithm
    product := if subtractReference then accumulated - reference else accumulated;
  end jacobianResult;

  input Real coefficient = 0, coordinate = 0, previous = 0, reference = 0;
  input Boolean subtractReference = false;
  output Real term = Rumoca.MathUtilities.fusedMultiplyAdd(coefficient, coordinate, previous);
  output Real rowProduct = jacobianResult(term, reference, subtractReference);
end Agibot089ResidentProducts;
