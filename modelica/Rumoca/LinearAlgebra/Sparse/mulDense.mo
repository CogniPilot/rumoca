// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
function mulDense "Product A*B of a CSC matrix and a dense matrix"
  input Integer nRows "Number of rows of A";
  input Integer colPtr[:] "Column starts";
  input Integer rowIdx[:] "Row of each stored entry";
  input Real values[size(rowIdx, 1)] "Value of each stored entry";
  input Real B[size(colPtr, 1) - 1, :] "Dense matrix";
  output Real C[nRows, size(B, 2)] "A*B";
protected
  Integer column[size(rowIdx, 1)] = entryColumns(colPtr, size(rowIdx, 1));
  Integer row;
  Integer col;
algorithm
  C := zeros(nRows, size(B, 2));
  for p in 1:size(rowIdx, 1) loop
    row := rowIdx[p];
    col := column[p];
    if row >= 1 and row <= nRows and col >= 1 and col <= size(B, 1) then
      C[row, :] := C[row, :] + values[p] * B[col, :];
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>Applies each stored entry to a whole row of the result, so the cost is
<code>nnz * size(B, 2)</code> multiply-adds. Each element of <code>C</code>
sums its terms in increasing column order of <code>A</code>.</p>
<pre>Sparse.mulDense(3, {1, 3, 4, 6}, {1, 2, 2, 1, 3}, {4, 2, 5, 1, 6}, [1, 0; 0, 1; 1, 1])
  // [5, 1; 2, 5; 6, 6]</pre>
</html>"));
end mulDense;
