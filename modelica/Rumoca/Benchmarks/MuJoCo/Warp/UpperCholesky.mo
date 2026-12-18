// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from Warp's Apache-2.0 scalar tile routines.
// SPDX-FileCopyrightText: Copyright (c) 2026 NVIDIA CORPORATION & AFFILIATES.
within Rumoca.Benchmarks.MuJoCo.Warp;
package UpperCholesky "Upper Cholesky factorization with ordered scalar residuals"
  function factor "Factor a positive definite A as transpose(U)*U"
    input Real A[:, size(A, 1)] "Only the upper triangle is read";
    output Real U[size(A, 1), size(A, 1)];
  protected
    Integer n = size(A, 1);
    Real diagonal;
    Real inverseDiagonal;
    Real entry;
  algorithm
    U := zeros(n, n);
    for row in 1:n loop
      diagonal := A[row, row];
      for previous in 1:row - 1 loop
        diagonal := subtractProduct(diagonal, U[previous, row], U[previous, row]);
      end for;
      assert(diagonal > 0, "Upper Cholesky requires a positive diagonal residual");
      U[row, row] := sqrt(diagonal);
      inverseDiagonal := 1 / U[row, row];
      for column in row + 1:n loop
        entry := A[row, column];
        for previous in 1:row - 1 loop
          entry := subtractProduct(entry, U[previous, column], U[previous, row]);
        end for;
        U[row, column] := entry * inverseDiagonal;
      end for;
    end for;
  end factor;

  function solveFactored "Solve transpose(U)*U*x=b using an existing factor"
    input Real U[:, size(U, 1)] "Upper triangular with positive diagonal";
    input Real b[size(U, 1)];
    output Real x[size(b, 1)];
  protected
    Real entry;
    Integer n = size(b, 1);
  algorithm
    x := zeros(n);
    for row in 1:n loop
      entry := b[row];
      for previous in 1:row - 1 loop
        entry := subtractProduct(entry, U[previous, row], x[previous]);
      end for;
      x[row] := entry / U[row, row];
    end for;
    for row in n:-1:1 loop
      entry := x[row];
      for next in row + 1:n loop
        entry := subtractProduct(entry, U[row, next], x[next]);
      end for;
      x[row] := entry / U[row, row];
    end for;
  end solveFactored;

  function solve "Factor one symmetric positive definite system and solve for x"
    input Real A[:, size(A, 1)] "Only the upper triangle is read";
    input Real b[size(A, 1)];
    output Real x[size(b, 1)];
  algorithm
    x := solveFactored(factor(A), b);
  end solve;

protected
  replaceable function subtractProduct "Subtract a separately rounded product"
    input Real residual;
    input Real left;
    input Real right;
    output Real result;
  algorithm
    result := residual - left * right;
  end subtractProduct;

  annotation(Documentation(info = "<html>
<p>Each upper-row entry starts from the original matrix element and
subtracts the previously completed row products in increasing order.
One reciprocal scales all off-diagonal entries in a row.
The two triangular substitutions visit each inner product in increasing
column order. The product and subtraction round separately.
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.FusedUpperCholesky\">FusedUpperCholesky</a>
uses the same algorithm with one rounding per product subtraction.</p>
<p>This order follows the scalar tile factorization and substitutions in
<a href=\"https://github.com/NVIDIA/warp/tree/v1.20.1/warp/native\">Warp 1.20.1</a>
on positive definite inputs. Inputs with zero or negative pivots are
outside that domain. Each off-diagonal entry of a row can be computed
independently once the diagonal and previous rows are available.</p>
</html>"));
end UpperCholesky;
