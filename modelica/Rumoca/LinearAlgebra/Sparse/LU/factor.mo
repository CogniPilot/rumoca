// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.LU;
function factor "Left-looking LU with partial row pivoting on a fixed CSC pattern"
  input Integer colPtr[:];
  input Integer rowIdx[:];
  input Real values[size(rowIdx,1)];
  input Integer capacity(min=0) "Maximum stored off-diagonal entries including fill";
  input Integer order[size(colPtr,1)-1] = 1:(size(colPtr,1)-1) "Column permutation";
  output Integer pivots[size(order,1)] "Original row of each pivot";
  output Real diagonal[size(order,1)];
  output Integer first[size(colPtr,1)] "Start of each factor column and one past the last";
  output Integer lower[size(order,1)] "First entry below the diagonal in each column";
  output Integer rows[capacity] "Original row indices";
  output Real entries[capacity] "Upper column, then unit-lower column without its diagonal";
  output Boolean ok;
protected
  Integer n = size(order,1);
  Boolean usedColumn[size(order,1)];
  Integer j;
algorithm
  usedColumn := fill(false,n);
  ok := n > 0 and Rumoca.LinearAlgebra.Sparse.isValid(n,colPtr,rowIdx);
  for k in 1:n loop
    j := order[k];
    if ok and j >= 1 and j <= n then
      ok := not usedColumn[j];
      usedColumn[j] := true;
    else
      ok := false;
    end if;
  end for;
  if ok then
    (pivots,diagonal,first,lower,rows,entries,ok,) :=
      Panels.factor(colPtr,rowIdx,values,order,zeros(capacity));
  else
    pivots := fill(0,n);
    diagonal := zeros(n);
    first := fill(1,n+1);
    lower := fill(1,n);
    rows := fill(0,capacity);
    entries := zeros(capacity);
  end if;
end factor;
