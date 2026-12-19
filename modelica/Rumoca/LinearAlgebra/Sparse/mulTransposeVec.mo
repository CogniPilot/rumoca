// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
function mulTransposeVec "Product transpose(A)*x of a CSC matrix and a vector"
  input Integer colPtr[:] "Column starts";
  input Integer rowIdx[:] "Row of each stored entry";
  input Real values[size(rowIdx, 1)] "Value of each stored entry";
  input Real x[:] "Vector with one element per row of A";
  output Real y[size(colPtr, 1) - 1] "transpose(A)*x";
protected
  Integer column[size(rowIdx, 1)] = entryColumns(colPtr, size(rowIdx, 1));
  Integer row;
  Integer col;
algorithm
  y := zeros(size(colPtr, 1) - 1);
  for p in 1:size(rowIdx, 1) loop
    row := rowIdx[p];
    col := column[p];
    if row >= 1 and row <= size(x, 1) and col >= 1 and col <= size(y, 1) then
      y[col] := y[col] + values[p] * x[row];
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>Each <code>y[j]</code> is the dot product of column <code>j</code> with
<code>x</code>, summed in increasing row order. No transposed copy of the
matrix is formed.</p>
<pre>Sparse.mulTransposeVec({1, 3, 4, 6}, {1, 2, 2, 1, 3}, {4, 2, 5, 1, 6}, {1, 1, 1})
  // {6, 5, 7}</pre>
</html>"));
end mulTransposeVec;
