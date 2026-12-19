// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
function isValid "Whether colPtr and rowIdx describe a CSC pattern with nRows rows"
  input Integer nRows "Number of rows";
  input Integer colPtr[:] "Column starts, one more than the number of columns";
  input Integer rowIdx[:] "Row of each stored entry";
  output Boolean valid "true when the pattern follows the storage convention";
protected
  Integer nCols = size(colPtr, 1) - 1;
  Integer nnz = size(rowIdx, 1);
  Integer column[size(rowIdx, 1)];
algorithm
  valid := nRows >= 0 and nCols >= 0 and colPtr[1] == 1 and colPtr[nCols + 1] == nnz + 1;
  for j in 1:nCols loop
    valid := valid and colPtr[j] <= colPtr[j + 1];
  end for;
  if valid then
    column := entryColumns(colPtr, nnz);
    for p in 1:nnz loop
      valid := valid and rowIdx[p] >= 1 and rowIdx[p] <= nRows;
      if p > 1 then
        if column[p] == column[p - 1] then
          valid := valid and rowIdx[p] > rowIdx[p - 1];
        end if;
      end if;
    end for;
  end if;
  annotation(Documentation(info = "<html>
<p>Checks the storage convention of the
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.UsersGuide\">UsersGuide</a>:
<code>colPtr[1] = 1</code>, <code>colPtr</code> never decreases and ends at
<code>size(rowIdx, 1) + 1</code>, and every row index lies in
<code>1:nRows</code> and strictly increases within its column.</p>
<pre>Sparse.isValid(3, {1, 3, 4, 6}, {1, 2, 2, 1, 3})  // true
Sparse.isValid(3, {1, 3, 4, 6}, {2, 1, 2, 1, 3})  // false: rows not increasing</pre>
</html>"));
end isValid;
