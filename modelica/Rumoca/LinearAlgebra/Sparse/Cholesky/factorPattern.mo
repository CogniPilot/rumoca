// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.Cholesky;
function factorPattern "Pattern of the factor L of a symmetric pattern, in a buffer of the worst-case size"
  input Integer colPtr[:] "Column starts of the lower triangle";
  input Integer rowIdx[:] "Row of each stored entry, at least its column";
  output Integer lColPtr[size(colPtr, 1)] "Column starts of L, diagonal included";
  output Integer lRowIdx[div((size(colPtr, 1) - 1) * size(colPtr, 1), 2)] "Rows of L; the first lnz are used";
  output Integer lnz "Number of stored entries of L";
protected
  Integer n = size(colPtr, 1) - 1;
  Integer nnz = size(rowIdx, 1);
  Integer parent[size(colPtr, 1) - 1];
  Integer colPtrT[size(colPtr, 1)];
  Integer rowIdxT[size(rowIdx, 1)];
  Integer source[size(rowIdx, 1)];
  Integer columnT[size(rowIdx, 1)];
  Integer mark[size(colPtr, 1) - 1];
  Integer count[size(colPtr, 1) - 1];
  Integer pairRow[div((size(colPtr, 1) - 2) * (size(colPtr, 1) - 1), 2)];
  Integer pairColumn[div((size(colPtr, 1) - 2) * (size(colPtr, 1) - 1), 2)];
  Integer pairs;
  Integer next[size(colPtr, 1) - 1];
  Integer k;
  Integer r;
  Integer q;
algorithm
  lColPtr := zeros(n + 1);
  lRowIdx := zeros(div(n * (n + 1), 2));
  parent := eliminationTree(colPtr, rowIdx);
  (colPtrT, rowIdxT, source) := Sparse.transpose(n, colPtr, rowIdx);
  columnT := Sparse.entryColumns(colPtrT, nnz);
  mark := zeros(n);
  count := ones(n);
  pairRow := zeros(size(pairRow, 1));
  pairColumn := zeros(size(pairColumn, 1));
  next := zeros(n);
  pairs := 0;
  // Row k of L is the set of columns reached by climbing the tree from each
  // entry of row k of A, stopping at k or at a column already reached
  // (Davis 2006, the row pattern by reach). Rows are visited in increasing order.
  for t in 1:nnz loop
    k := columnT[t];
    r := rowIdxT[t];
    if k >= 1 and k <= n then
      mark[k] := k;
    end if;
    for step in 1:n loop
      if r >= 1 and r < k then
        if mark[r] <> k then
          mark[r] := k;
          count[r] := count[r] + 1;
          pairs := pairs + 1;
          if pairs <= size(pairRow, 1) then
            pairRow[pairs] := k;
            pairColumn[pairs] := r;
          end if;
          r := parent[r];
        else
          r := 0;
        end if;
      end if;
    end for;
  end for;
  lColPtr[1] := 1;
  for j in 1:n loop
    lColPtr[j + 1] := lColPtr[j] + count[j];
    lRowIdx[lColPtr[j]] := j;
    next[j] := lColPtr[j] + 1;
  end for;
  lnz := lColPtr[n + 1] - 1;
  // The pairs arrive in increasing row order, so each column's rows end up sorted.
  for p in 1:size(pairRow, 1) loop
    if p <= pairs then
      r := pairColumn[p];
      if r >= 1 and r <= n then
        q := next[r];
        if q >= 1 and q <= size(lRowIdx, 1) then
          lRowIdx[q] := pairRow[p];
        end if;
        next[r] := q + 1;
      end if;
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>Computes the pattern of the unit lower triangular factor <code>L</code>,
diagonal included: <code>lColPtr</code> and the first <code>lnz</code>
entries of <code>lRowIdx</code>, with the diagonal first in each column and
rows increasing. The buffer has the size of a dense lower triangle, so the
caller needs no size in advance; use
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.analyze\">analyze</a>
for exact-size results. Each climb up the tree takes at most
<code>n</code> steps.</p>
<pre>(lColPtr, lRowIdx, lnz) := Cholesky.factorPattern({1, 3, 5, 7, 8}, {1, 4, 2, 4, 3, 4, 4});
// arrow matrix, no fill: lnz = 7, lColPtr = {1, 3, 5, 7, 8}</pre>
</html>"));
end factorPattern;
