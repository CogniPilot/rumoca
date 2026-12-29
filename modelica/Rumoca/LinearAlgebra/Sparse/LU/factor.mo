// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.LU;
function factor "Left-looking LU with partial row pivoting on a fixed CSC pattern"
  import T = Rumoca.LinearAlgebra.Transformations;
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
  Boolean usedRow[size(order,1)];
  Boolean usedColumn[size(order,1)];
  Real column[size(order,1)];
  Integer next;
  Integer slot;
  Integer pivot;
  Integer j;
  Real largest;
  Real coefficient;
algorithm
  pivots := fill(0,n);
  diagonal := zeros(n);
  first := fill(1,n+1);
  lower := fill(1,n);
  rows := fill(0,capacity);
  entries := zeros(capacity);
  usedRow := fill(false,n);
  usedColumn := fill(false,n);
  ok := n > 0 and Rumoca.LinearAlgebra.Sparse.isValid(n,colPtr,rowIdx);
  next := 1;
  for k in 1:n loop
    j := order[k];
    if ok and j >= 1 and j <= n then
      ok := not usedColumn[j];
      usedColumn[j] := true;
    else
      ok := false;
    end if;
    if ok then
      column := zeros(n);
      for offset in 1:min(colPtr[j+1]-colPtr[j],size(rowIdx,1)) loop
        slot := colPtr[j]+offset-1;
        column[rowIdx[slot]] := values[slot];
      end for;
      for p in 1:k-1 loop
        coefficient := column[pivots[p]];
        if coefficient <> 0 then
          if next <= capacity then
            rows[next] := pivots[p];
            entries[next] := coefficient;
            next := next+1;
          else
            ok := false;
          end if;
          for offset in 1:min(first[p+1]-lower[p],size(entries,1)) loop
            slot := lower[p]+offset-1;
            column[rows[slot]] := T.eliminate(column[rows[slot]],coefficient,entries[slot]);
          end for;
        end if;
      end for;
      lower[k] := next;
      pivot := 0;
      largest := 0;
      for i in 1:n loop
        if not usedRow[i] and T.preferPivot(column[i],largest,i == j) then
          largest := column[i];
          pivot := i;
        end if;
      end for;
      ok := ok and pivot > 0 and abs(largest) > 0;
      if ok then
        pivots[k] := pivot;
        diagonal[k] := largest;
        usedRow[pivot] := true;
        for i in 1:n loop
          if not usedRow[i] and column[i] <> 0 then
            if next <= capacity then
              rows[next] := i;
              entries[next] := T.normalize(column[i],largest);
              next := next+1;
            else
              ok := false;
            end if;
          end if;
        end for;
      end if;
      first[k+1] := next;
    end if;
  end for;
end factor;
