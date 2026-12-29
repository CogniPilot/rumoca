// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package ColumnLU "Partial pivoting with ordered updates down contiguous columns"
  import T = Rumoca.LinearAlgebra.Transformations;

  function factor "Record row exchanges and store L below the diagonal of U"
    input Real A[:,size(A,1)];
    output Real LU[size(A,1),size(A,1)];
    output Integer pivots[size(A,1)];
    output Boolean accepted;
  protected
    Integer n = size(A,1);
    Integer pivot;
    Real diagonal;
    Real candidate;
    Real swap;
    Real coefficient;
  algorithm
    LU := A;
    pivots := fill(0,n);
    accepted := StructuralRank.packed(LU,0);
    for k in 1:n loop
      if not accepted then
        break;
      end if;
      // The active column and pivot row together cover every entry
      // before it leaves the trailing matrix. A non-finite update cannot
      // turn finite under later subtract-multiply operations.
      pivot := k;
      diagonal := LU[k,k];
      accepted := T.finite(diagonal);
      for i in k+1:n loop
        candidate := LU[i,k];
        accepted := accepted and T.finite(candidate);
        if T.preferPivot(candidate,diagonal,false) then
          pivot := i;
          diagonal := candidate;
        end if;
      end for;
      if not accepted or diagonal == 0.0 then
        accepted := false;
        break;
      end if;
      pivots[k] := pivot;
      if pivot <> k then
        for j in 1:n loop
          swap := LU[k,j];
          LU[k,j] := LU[pivot,j];
          LU[pivot,j] := swap;
        end for;
      end if;
      for i in k+1:n loop
        LU[i,k] := T.multiplier(LU[i,k],diagonal);
      end for;
      for j in k+1:n loop
        coefficient := LU[k,j];
        if not T.finite(coefficient) then
          accepted := false;
          break;
        end if;
        if coefficient <> 0.0 then
          for i in k+1:n loop
            LU[i,j] := T.eliminate(LU[i,j],coefficient,LU[i,k]);
          end for;
        end if;
      end for;
    end for;
  end factor;

  function solve "Apply an accepted factor to one right-hand side"
    input Real LU[:,size(LU,1)];
    input Integer pivots[size(LU,1)];
    input Real b[size(LU,1)];
    output Real x[size(LU,1)];
  protected
    Integer n = size(LU,1);
    Real value;
  algorithm
    x := b;
    for k in 1:n loop
      value := x[k];
      x[k] := x[pivots[k]];
      x[pivots[k]] := value;
    end for;
    for k in 1:n loop
      value := x[k];
      for i in k+1:n loop
        x[i] := T.eliminate(x[i],value,LU[i,k]);
      end for;
    end for;
    for k in n:-1:1 loop
      value := T.normalize(x[k],LU[k,k]);
      x[k] := value;
      for i in 1:k-1 loop
        x[i] := T.eliminate(x[i],value,LU[i,k]);
      end for;
    end for;
  end solve;

  annotation(Documentation(info="<html>
<p>Use this variant for in-place solves on column-major storage. It chooses
the first maximum in each pivot column, exchanges entire rows and applies
each elimination before advancing. It rejects zero pivots and non-finite
factors. Only use the factors if <code>accepted</code> is true.</p>
<p>Use <a href=\"modelica://Rumoca.LinearAlgebra.factorDense\">factorDense</a>
for a blocked factorization with a user-specified pivot tolerance.</p>
</html>"));
end ColumnLU;
