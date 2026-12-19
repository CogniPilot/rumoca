// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
function mulVec "Product A*x of a CSC matrix and a vector"
  input Integer nRows "Number of rows of A";
  input Integer colPtr[:] "Column starts";
  input Integer rowIdx[:] "Row of each stored entry";
  input Real values[size(rowIdx, 1)] "Value of each stored entry";
  input Real x[size(colPtr, 1) - 1] "Vector";
  output Real y[nRows] "A*x";
protected
  Integer column[size(rowIdx, 1)] = entryColumns(colPtr, size(rowIdx, 1));
  Integer row;
  Integer col;
algorithm
  y := zeros(nRows);
  for p in 1:size(rowIdx, 1) loop
    row := rowIdx[p];
    col := column[p];
    if row >= 1 and row <= nRows and col >= 1 and col <= size(x, 1) then
      y[row] := y[row] + values[p] * x[col];
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>Accumulates every stored entry into its row, column by column. Each
<code>y[i]</code> sums its terms in increasing column order, the order of
the dense product <code>A*x</code> restricted to the pattern.</p>
<pre>Sparse.mulVec(3, {1, 3, 4, 6}, {1, 2, 2, 1, 3}, {4, 2, 5, 1, 6}, {1, 1, 1})
  // {5, 7, 6}</pre>
</html>"));
end mulVec;
