// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.LU;
function solve "Apply a successful LU factorization to one right-hand side"
  input Integer order[:] "Column permutation passed to factor";
  input Integer pivots[size(order,1)];
  input Real diagonal[size(order,1)];
  input Integer first[size(order,1)+1];
  input Integer lower[size(order,1)];
  input Integer rows[:];
  input Real entries[size(rows,1)];
  input Real b[size(order,1)];
  output Real x[size(order,1)];
protected
  Integer n = size(order,1);
  Real work[size(order,1)];
algorithm
  work := Panels.substitute(pivots,diagonal,first,lower,rows,entries,b);
  x := zeros(n);
  for k in 1:n loop
    x[order[k]] := work[pivots[k]];
  end for;
end solve;
