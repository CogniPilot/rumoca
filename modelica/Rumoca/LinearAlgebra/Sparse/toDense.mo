// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
function toDense "Dense matrix of a CSC matrix"
  input Integer nRows "Number of rows";
  input Integer colPtr[:] "Column starts";
  input Integer rowIdx[:] "Row of each stored entry";
  input Real values[size(rowIdx, 1)] "Value of each stored entry";
  output Real A[nRows, size(colPtr, 1) - 1] "Dense matrix, zero outside the pattern";
protected
  Integer column[size(rowIdx, 1)] = entryColumns(colPtr, size(rowIdx, 1));
  Integer row;
  Integer col;
algorithm
  A := zeros(nRows, size(colPtr, 1) - 1);
  for p in 1:size(rowIdx, 1) loop
    row := rowIdx[p];
    col := column[p];
    if row >= 1 and row <= nRows and col >= 1 and col <= size(colPtr, 1) - 1 then
      A[row, col] := values[p];
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>Expands a matrix stored as described in the
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.UsersGuide\">UsersGuide</a>.
Entries outside the pattern are zero.</p>
<pre>Sparse.toDense(3, {1, 3, 4, 6}, {1, 2, 2, 1, 3}, {4, 2, 5, 1, 6})
  // [4, 0, 1; 2, 5, 0; 0, 0, 6]</pre>
</html>"));
end toDense;
