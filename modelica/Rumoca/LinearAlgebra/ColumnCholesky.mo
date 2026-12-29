// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from NablaEngine g1_engine/source.py, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/source.py
within Rumoca.LinearAlgebra;
package ColumnCholesky "Cholesky with successive fused column updates and reciprocal pivots"
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;

  function inverseSquareRoot
    input Real x;
    output Real y;
  algorithm
    y := 1/sqrt(x);
  end inverseSquareRoot;

  function pivot "Return the factor diagonal and the refined inverse"
    replaceable function estimate = inverseSquareRoot;
    input Real x[1];
    output Real y[2];
  protected
    Real diagonal, s;
  algorithm
    diagonal := max(1e-30,x[1]);
    s := estimate(diagonal);
    y[2] := s*fma(-0.5*diagonal*s,s,1.5);
    y[1] := diagonal*y[2];
  end pivot;

  function reciprocal "When reusing a factor the reciprocal must be computed from its rounded diagonal"
    input Real x[1];
    output Real y[1];
  algorithm
    y[1] := 1/x[1];
  end reciprocal;

  function quotient "Divide by the factor diagonal with one final rounding"
    input Real rhs, diagonal;
    output Real result[1];
  algorithm
    result := {rhs/diagonal};
  end quotient;

  function backSubstitute "Complete the triangular solve in the forward kernel's block order"
    input Real factor[:,:];
    input Real rhs[size(factor,1)], inverse[size(factor,1)];
    input Boolean reuseOrder = false "Use the grouped reduction order of chol_back32";
    output Real solution[size(factor,1)];
  protected
    Integer n = size(factor,1);
    Integer first = min(32,size(factor,1));
    Real value;
  algorithm
    assert(size(factor,2)==size(factor,1), "Expected a square factor");
    solution := rhs;
    for j in n:-1:1 loop
      value := solution[j];
      // The wide factorization completes trailing columns in descending
      // order. A solve that reuses the factor visits them in ascending order.
      if not reuseOrder and n >= 36 and n <= 48 then
        for k in n:-1:max(first,j)+1 loop
          value := fma(-factor[k,j],solution[k],value);
        end for;
      else
        for k in max(first,j)+1:n loop
          value := fma(-factor[k,j],solution[k],value);
        end for;
      end if;
      if reuseOrder then
        // Reuse visits blocks from the bottom up, but columns inside each
        // block from left to right. The two orders round differently.
        for blockIndex in div(first-1,8):-1:0 loop
          for k in max(j+1,8*blockIndex+1):min(first,8*blockIndex+8) loop
            value := fma(-factor[k,j],solution[k],value);
          end for;
        end for;
      else
        for k in first:-1:j+1 loop
          value := fma(-factor[k,j],solution[k],value);
        end for;
      end if;
      solution[j] := value*inverse[j];
    end for;
  end backSubstitute;

  function solveFactored "Solve a new right-hand side using an existing lower Cholesky factor"
    input Real factor[:,:];
    input Real rhs[size(factor,1)];
    output Real solution[size(factor,1)];
  protected
    Real inverse[size(factor,1)];
  algorithm
    assert(size(factor,2)==size(factor,1), "Expected a square factor");
    solution := rhs;
    for j in 1:size(factor,1) loop
      inverse[j] := 1/factor[j,j];
      solution[j] := inverse[j]*solution[j];
      for i in j+1:size(factor,1) loop
        solution[i] := fma(-factor[i,j],solution[j],solution[i]);
      end for;
    end for;
    solution := backSubstitute(factor,solution,inverse,true);
  end solveFactored;

  function solve "Factor a positive definite matrix and solve for a single right-hand side"
    replaceable function inverseRoot = inverseSquareRoot;
    function diagonalPair = pivot(redeclare function estimate = inverseRoot);
    input Real matrix[:,:];
    input Real rhs[size(matrix,1)];
    output Real solution[size(matrix,1)];
    output Real factor[size(matrix,1),size(matrix,1)]
      "Lower triangle holds the Cholesky factor, strict upper triangle retains the input";
  protected
    Integer n = size(matrix,1);
    Real inverse[size(matrix,1)];
    Real diagonal, pair[2], entry, projected;
  algorithm
    assert(size(matrix,2)==size(matrix,1), "Expected a square matrix");
    factor := matrix;
    solution := rhs;
    inverse := zeros(n);
    for i in 1:n loop
      diagonal := matrix[i,i];
      projected := rhs[i];
      // Apply each column contribution in ascending order. Holding one
      // entry through the reduction avoids updating a whole trailing block.
      for j in 1:i-1 loop
        entry := matrix[i,j];
        for k in 1:j-1 loop
          entry := fma(-factor[i,k],factor[j,k],entry);
        end for;
        entry := entry*inverse[j];
        factor[i,j] := entry;
        projected := fma(-entry,solution[j],projected);
        diagonal := fma(-entry,entry,diagonal);
      end for;
      pair := diagonalPair({diagonal});
      inverse[i] := pair[2];
      factor[i,i] := pair[1];
      solution[i] := inverse[i]*projected;
    end for;
    solution := backSubstitute(factor,solution,inverse);
  end solve;
end ColumnCholesky;
