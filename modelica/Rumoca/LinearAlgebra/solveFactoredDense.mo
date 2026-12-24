// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
function solveFactoredDense "Apply row exchanges and triangular solves to an accepted LU factorization"
  input Real LU[:,size(LU,1)];
  input Integer pivots[size(LU,1)];
  input Real B[size(LU,1),:];
  output Real X[size(LU,1),size(B,2)];
protected
  parameter Integer n = size(LU,1);
  Real Y[size(B,1),size(B,2)];
  Integer p;
algorithm
  X := zeros(n,size(B,2));
  Y := B;
  for r in 1:n loop
    if pivots[r] <> r then
      Y[{r, pivots[r]}, :] := Y[{pivots[r], r}, :];
    end if;
  end for;
  for i in 2:n loop
    for rhs in 1:size(B, 2) loop
      Y[i, rhs] := Y[i, rhs] - sum(LU[i, l] * Y[l, rhs] for l in 1:i - 1);
    end for;
  end for;
  for reverseIndex in 1:n loop
    p := n - reverseIndex + 1;
    for rhs in 1:size(B, 2) loop
      X[p, rhs] := (Y[p, rhs] - sum(LU[p, l] * X[l, rhs] for l in n - reverseIndex + 2:n)) / LU[p, p];
    end for;
  end for;
end solveFactoredDense;
