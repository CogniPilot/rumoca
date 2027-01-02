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
    annotation(Documentation(info="<html>
<p>For a square system, check <code>accepted</code> before reusing the result. A zero
pivot or nonfinite active column can stop factorization early. The strict lower
triangle stores the multipliers of L, whose diagonal is implicitly one. U occupies the
diagonal and upper triangle.</p>
<p>Each pivot entry specifies the row exchanged with the current row at that step. Pass
the full sequence and packed matrix to
<a href=\"modelica://Rumoca.LinearAlgebra.ColumnLU.solve\">solve</a>.</p>
</html>"));
  end factor;

  function permute "Apply row exchanges in factorization order"
    input Integer pivots[:];
    input Real b[size(pivots,1)];
    output Real x[size(pivots,1)];
  protected
    Real value;
  algorithm
    x := b;
    for k in 1:size(pivots,1) loop
      value := x[k];
      x[k] := x[pivots[k]];
      x[pivots[k]] := value;
    end for;
  end permute;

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
    x := permute(pivots,x);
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
    annotation(Documentation(info="<html>
<p>Use the matrix and pivot sequence from an accepted
<a href=\"modelica://Rumoca.LinearAlgebra.ColumnLU.factor\">factor</a> call. Pass the
right-hand side in its original row order. The solve applies the row exchanges
internally.</p>
<p>For this example, keep both calls in the algorithm of a local function. Calling
them directly in the model can fail in Rumoca. The function checks that factorization
succeeded before solving the system.</p>
<pre>model LUWrapped
function solveTwo
 input Real A[2,2];
 input Real b[2];
 output Real x[2];
protected
 Real LU[2,2];
 Integer p[2];
 Boolean ok;
algorithm
 (LU,p,ok) := Rumoca.LinearAlgebra.ColumnLU.factor(A);
 assert(ok,&quot;Expected nonsingular system&quot;);
 x := Rumoca.LinearAlgebra.ColumnLU.solve(LU,p,b);
end solveTwo;
Real x[2];
equation
 x = solveTwo([0,1;2,3],{2,8});
end LUWrapped;
</pre>
<p>Simulate <code>LUWrapped</code> at time zero. Expect <code>x = {1,2}</code>.
The first pivot exchanges the two rows. Multiplying the original matrix by
<code>x</code> recovers <code>{2,8}</code>.</p>
</html>"));
  end solve;

  function pattern "Index the strict lower and upper triangles in solve order"
    input Real LU[:,size(LU,1)];
    output Integer ptr[2*size(LU,1)+1];
    output Integer row[size(LU,1)*(size(LU,1)-1)];
  protected
    Integer n = size(LU,1);
    Integer next = 1;
    Integer k, first, last;
  algorithm
    ptr := fill(1,2*n+1);
    row := fill(0,n*(n-1));
    for j in 1:2*n loop
      k := if j <= n then j else 2*n+1-j;
      first := if j <= n then k+1 else 1;
      last := if j <= n then n else k-1;
      for i in max(1,first):min(n,last) loop
        if LU[i,k] <> 0.0 then
          row[next] := i;
          next := next+1;
        end if;
      end for;
      ptr[j+1] := next;
    end for;
  end pattern;

  function solveListed "Reuse an accepted factor and the pattern built from that factor"
    input Real LU[:,size(LU,1)];
    input Integer pivots[size(LU,1)];
    input Integer ptr[2*size(LU,1)+1];
    input Integer row[size(LU,1)*(size(LU,1)-1)];
    input Real b[size(LU,1)];
    output Real x[size(LU,1)];
    output Boolean accepted;
  protected
    Integer n = size(LU,1);
    Integer zeros[size(LU,1)];
    Integer count = 0;
    Integer kept, k, i, first, last;
    Real value;
  algorithm
    x := b;
    x := permute(pivots,x);
    // A product by zero can still change the sign of a zero result.
    // Track both signs since Real equality does not distinguish them.
    zeros := fill(0,n);
    for r in 1:n loop
      if x[r] == 0.0 then
        count := count+1;
        zeros[count] := r;
      end if;
    end for;
    accepted := true;
    for j in 1:2*n loop
      k := if j <= n then j else 2*n+1-j;
      first := if j <= n then k+1 else 1;
      last := if j <= n then n else k-1;
      if j > n then
        x[k] := T.normalize(x[k],LU[k,k]);
      end if;
      value := x[k];
      if T.finite(value) then
        if ptr[j] < 1 or ptr[j+1] < ptr[j] or ptr[j+1] > size(row,1)+1 then
          accepted := false;
          break;
        end if;
        for p in max(1,ptr[j]):min(size(row,1),ptr[j+1]-1) loop
          i := row[p];
          if i < first or i > last then
            accepted := false;
            break;
          end if;
          x[i] := T.eliminate(x[i],value,LU[i,k]);
        end for;
        if not accepted then
          break;
        end if;
        kept := 0;
        for p in 1:min(n,count) loop
          i := zeros[p];
          if first <= i and i <= last and LU[i,k] == 0.0 then
            x[i] := T.eliminate(x[i],value,LU[i,k]);
          end if;
          if x[i] == 0.0 then
            kept := kept+1;
            zeros[kept] := i;
          end if;
        end for;
        count := kept;
      else
        for r in max(1,first):min(n,last) loop
          x[r] := T.eliminate(x[r],value,LU[r,k]);
        end for;
      end if;
    end for;
  end solveListed;

  annotation(Documentation(info="<html>
<p>Use this variant for in-place solves on column-major storage. It chooses
the first maximum in each pivot column, exchanges entire rows and applies
each elimination before advancing. It rejects zero pivots and non-finite
factors. Only use the factors if <code>accepted</code> is true.</p>
<p>Use <a href=\"modelica://Rumoca.LinearAlgebra.factorDense\">factorDense</a>
for a blocked factorization with a user-specified pivot tolerance.</p>
</html>"));
end ColumnLU;
