// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.LU;
function solve "Apply a successful LU factorization to one right-hand side"
  import T = Rumoca.LinearAlgebra.Transformations;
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
  Integer r;
  Integer slot;
algorithm
  work := b;
  for k in 1:n loop
    for offset in 1:min(first[k+1]-lower[k],size(entries,1)) loop
      slot := lower[k]+offset-1;
      r := rows[slot];
      work[r] := T.eliminate(work[r],work[pivots[k]],entries[slot]);
    end for;
  end for;
  x := zeros(n);
  for k in n:-1:1 loop
    x[order[k]] := T.normalize(work[pivots[k]],diagonal[k]);
    for offset in 1:min(lower[k]-first[k],size(entries,1)) loop
      slot := first[k]+offset-1;
      r := rows[slot];
      work[r] := T.eliminate(work[r],x[order[k]],entries[slot]);
    end for;
  end for;
end solve;
