// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
function transpose "Pattern of transpose(A) and where each of its entries comes from"
  input Integer nRows "Number of rows of A";
  input Integer colPtr[:] "Column starts of A";
  input Integer rowIdx[:] "Row of each stored entry of A";
  output Integer colPtrT[nRows + 1] "Column starts of transpose(A)";
  output Integer rowIdxT[size(rowIdx, 1)] "Row of each stored entry of transpose(A)";
  output Integer source[size(rowIdx, 1)] "Entry of A that entry q of transpose(A) holds";
protected
  Integer nnz = size(rowIdx, 1);
  Integer column[size(rowIdx, 1)] = entryColumns(colPtr, size(rowIdx, 1));
  Integer next[nRows];
  Integer row;
  Integer q;
algorithm
  colPtrT := zeros(nRows + 1);
  rowIdxT := zeros(nnz);
  source := zeros(nnz);
  next := zeros(nRows);
  for p in 1:nnz loop
    row := rowIdx[p];
    if row >= 1 and row <= nRows then
      next[row] := next[row] + 1;
    end if;
  end for;
  colPtrT[1] := 1;
  for r in 1:nRows loop
    colPtrT[r + 1] := colPtrT[r] + next[r];
    next[r] := colPtrT[r];
  end for;
  for p in 1:nnz loop
    row := rowIdx[p];
    if row >= 1 and row <= nRows then
      q := next[row];
      if q >= 1 and q <= nnz then
        rowIdxT[q] := column[p];
        source[q] := p;
      end if;
      next[row] := q + 1;
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>A counting sort of the entries by row (Davis 2006, <code>cs_transpose</code>).
The values of <code>transpose(A)</code> are <code>values[source]</code>, so
the pattern is computed once and every later transpose is a gather. The
entries of each column of the result come out in increasing row order,
because the entries of <code>A</code> are visited column by column.</p>
<pre>(colPtrT, rowIdxT, source) := Sparse.transpose(3, {1, 3, 4, 6}, {1, 2, 2, 1, 3});
// colPtrT = {1, 3, 5, 6}, rowIdxT = {1, 3, 1, 2, 3}, source = {1, 4, 2, 3, 5}</pre>
</html>"));
end transpose;
