// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
function fromDense "Values of a dense matrix on a given CSC pattern"
  input Real A[:, :] "Dense matrix";
  input Integer colPtr[size(A, 2) + 1] "Column starts";
  input Integer rowIdx[:] "Row of each stored entry";
  output Real values[size(rowIdx, 1)] "A[rowIdx[p], column of p] for every entry p";
protected
  Integer column[size(rowIdx, 1)] = entryColumns(colPtr, size(rowIdx, 1));
  Integer row;
  Integer col;
algorithm
  values := zeros(size(rowIdx, 1));
  for p in 1:size(rowIdx, 1) loop
    row := rowIdx[p];
    col := column[p];
    if row >= 1 and row <= size(A, 1) and col >= 1 and col <= size(A, 2) then
      values[p] := A[row, col];
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>Reads the stored entries of <code>A</code> on the pattern
<code>(colPtr, rowIdx)</code>; entries of <code>A</code> outside the
pattern are ignored. It is the inverse of
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.toDense\">toDense</a> on
the pattern.</p>
<pre>Sparse.fromDense([4, 0, 1; 2, 5, 0; 0, 0, 6], {1, 3, 4, 6}, {1, 2, 2, 1, 3})
  // {4, 2, 5, 1, 6}</pre>
</html>"));
end fromDense;
