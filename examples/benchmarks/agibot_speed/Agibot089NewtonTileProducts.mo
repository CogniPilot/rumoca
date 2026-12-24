// SPDX-License-Identifier: Apache-2.0
// Tile products follow MuJoCo Warp 4.1.0, block_cholesky.py.
// Copyright 2025 The Newton Developers.
model Agibot089NewtonTileProducts "Tile products of the blocked SONIC 089 Newton solve"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function subtractProduct
    input Real a[16], b[16], base;
    output Real result;
  protected
    Real productSum;
  algorithm
    productSum := 0;
    for k in 1:16 loop
      productSum := fusedMultiplyAdd(a[k], b[k], productSum);
    end for;
    result := base - productSum;
  end subtractProduct;

  function subtractSubtile
    input Real left[4, 16], right[2, 16], panel[4, 2];
    output Real updated[4, 2];
  algorithm
    updated := {{subtractProduct(left[row, :], right[column, :], panel[row, column])
      for column in 1:2} for row in 1:4};
  end subtractSubtile;

  function subtractMatrixProduct
    input Real left[32, 4, 16], right[32, 2, 16], panel[32, 4, 2];
    output Real updated[32, 4, 2];
  algorithm
    updated := {subtractSubtile(left[lane, :, :], right[lane, :, :], panel[lane, :, :]) for lane in 1:32};
  end subtractMatrixProduct;

  function subtractVectorProduct
    input Real left[16, 16], right[16], segment[16];
    output Real updated[16];
  algorithm
    updated := {subtractProduct(left[row, :], right, segment[row]) for row in 1:16};
  end subtractVectorProduct;

  function searchLaneTerms
    input Real gradient[64], solution[64];
    input Integer lane(min=1, max=32);
    output Real terms[2];
  algorithm
    terms := if lane <= 29 then
      {fusedMultiplyAdd(solution[lane + 32], solution[lane + 32], solution[lane]*solution[lane]),
       fusedMultiplyAdd(gradient[lane + 32], solution[lane + 32], gradient[lane]*solution[lane])}
      else {solution[lane]*solution[lane], gradient[lane]*solution[lane]};
  end searchLaneTerms;

  function searchTerms
    input Real gradient[64], solution[64];
    output Real terms[32, 2];
  algorithm
    terms := {searchLaneTerms(gradient, solution, lane) for lane in 1:32};
  end searchTerms;

  input Real left[32, 4, 16] = zeros(32, 4, 16);
  input Real right[32, 2, 16] = zeros(32, 2, 16);
  input Real panel[32, 4, 2] = zeros(32, 4, 2);
  input Real matrix[16, 16] = zeros(16, 16);
  input Real vector[16] = zeros(16);
  input Real segment[16] = zeros(16);
  input Real gradient[64] = zeros(64);
  input Real solution[64] = zeros(64);
  output Real updatedPanel[32, 4, 2] = subtractMatrixProduct(left, right, panel);
  output Real updatedSegment[16] = subtractVectorProduct(matrix, vector, segment);
  output Real localSearchTerms[32, 2] = searchTerms(gradient, solution);
end Agibot089NewtonTileProducts;
