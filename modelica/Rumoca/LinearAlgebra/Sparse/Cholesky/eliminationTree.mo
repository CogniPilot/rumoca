// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.Cholesky;
function eliminationTree "Parent of each column in the elimination tree of a symmetric pattern"
  input Integer colPtr[:] "Column starts of the lower triangle";
  input Integer rowIdx[:] "Row of each stored entry, at least its column";
  output Integer parent[size(colPtr, 1) - 1] "Parent column, 0 for a root";
protected
  Integer n = size(colPtr, 1) - 1;
  Integer nnz = size(rowIdx, 1);
  Integer colPtrT[size(colPtr, 1)];
  Integer rowIdxT[size(rowIdx, 1)];
  Integer source[size(rowIdx, 1)];
  Integer columnT[size(rowIdx, 1)];
  Integer ancestor[size(colPtr, 1) - 1];
  Integer k;
  Integer r;
  Integer next;
algorithm
  parent := zeros(n);
  ancestor := zeros(n);
  (colPtrT, rowIdxT, source) := Sparse.transpose(n, colPtr, rowIdx);
  columnT := Sparse.entryColumns(colPtrT, nnz);
  // Liu's algorithm with path compression (Davis 2006, cs_etree): row k of
  // the lower triangle, column by column of its transpose, links every
  // column it reaches to k.
  for q in 1:nnz loop
    k := columnT[q];
    r := rowIdxT[q];
    for step in 1:n loop
      if r >= 1 and r < k then
        next := ancestor[r];
        ancestor[r] := k;
        if next == 0 then
          parent[r] := k;
        end if;
        r := next;
      end if;
    end for;
  end for;
  annotation(Documentation(info = "<html>
<p>Column <code>j</code> of the factor <code>L</code> updates column
<code>parent[j]</code> first: the parent is the row of the first
off-diagonal nonzero of column <code>j</code> of <code>L</code>. The tree
fixes the pattern of <code>L</code> and the order the factorization may
use. The walk from each entry climbs strictly upward, so it takes at most
<code>n</code> steps.</p>
<pre>// arrow matrix: every column is coupled to the last one
Cholesky.eliminationTree({1, 3, 5, 7, 8}, {1, 4, 2, 4, 3, 4, 4})  // {4, 4, 4, 0}</pre>
</html>"));
end eliminationTree;
