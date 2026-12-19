// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
function entryColumns "Column of every stored entry of a CSC pattern"
  input Integer colPtr[:] "Column starts of a valid pattern";
  input Integer nnz "Number of stored entries, colPtr[end] - 1";
  output Integer column[nnz] "column[p] is the column holding entry p";
protected
  Integer nCols = size(colPtr, 1) - 1;
  Integer starts[nnz + 1] "Number of columns whose first entry is at each position";
  Integer current;
  Integer first;
algorithm
  starts := zeros(nnz + 1);
  for j in 1:nCols loop
    first := colPtr[j];
    if first >= 1 and first <= size(starts, 1) then
      starts[first] := starts[first] + 1;
    end if;
  end for;
  current := 0;
  for p in 1:size(column, 1) loop
    current := current + starts[p];
    column[p] := current;
  end for;
  annotation(Documentation(info = "<html>
<p>Expands <code>colPtr</code> so a loop can visit the stored entries in
order with a fixed trip count: entry <code>p</code> lies in column
<code>column[p]</code>. Column <code>j</code> starts at
<code>colPtr[j]</code>, so the column of entry <code>p</code> is the number
of columns starting at or before <code>p</code>; empty columns start where
the next column starts and are skipped by the count. The cost is
<code>nCols + nnz</code> Integer operations.</p>
<pre>Sparse.entryColumns({1, 1, 3, 4}, 3)  // {2, 2, 3}: column 1 is empty</pre>
</html>"));
end entryColumns;
