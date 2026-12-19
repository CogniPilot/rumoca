// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
function symmetricMulVec "Product A*x of a symmetric matrix stored by its lower triangle"
  input Integer colPtr[:] "Column starts of the lower triangle";
  input Integer rowIdx[:] "Row of each stored entry, at least its column";
  input Real values[size(rowIdx, 1)] "Value of each stored entry";
  input Real x[size(colPtr, 1) - 1] "Vector";
  output Real y[size(colPtr, 1) - 1] "A*x";
protected
  Integer column[size(rowIdx, 1)] = entryColumns(colPtr, size(rowIdx, 1));
  Integer row;
  Integer col;
algorithm
  y := zeros(size(colPtr, 1) - 1);
  for p in 1:size(rowIdx, 1) loop
    row := rowIdx[p];
    col := column[p];
    if row >= 1 and row <= size(x, 1) and col >= 1 and col <= size(x, 1) then
      y[row] := y[row] + values[p] * x[col];
      if row <> col then
        y[col] := y[col] + values[p] * x[row];
      end if;
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>The matrix stores only its lower triangle, diagonal included (see the
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.UsersGuide\">UsersGuide</a>);
each off-diagonal entry is applied to both of its mirror positions. This is
the form <a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky\">Cholesky</a>
factors, so a residual <code>b - A*x</code> needs no second copy of the
matrix.</p>
<pre>// A = [4, 1, 0; 1, 3, 2; 0, 2, 5], lower triangle by columns
Sparse.symmetricMulVec({1, 3, 5, 6}, {1, 2, 2, 3, 3}, {4, 1, 3, 2, 5}, {1, 1, 1})
  // {5, 6, 7}</pre>
</html>"));
end symmetricMulVec;
