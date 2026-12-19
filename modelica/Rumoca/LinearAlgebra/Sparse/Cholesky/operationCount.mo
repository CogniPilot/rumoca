// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.Cholesky;
function operationCount "Length of the elimination schedule of a symmetric pattern"
  input Integer colPtr[:] "Column starts of the lower triangle";
  input Integer rowIdx[:] "Row of each stored entry, at least its column";
  output Integer nOps "Steps of the schedule analyze returns";
protected
  Integer n = size(colPtr, 1) - 1;
  Integer lColPtr[size(colPtr, 1)];
  Integer lRowIdx[div((size(colPtr, 1) - 1) * size(colPtr, 1), 2)];
  Integer lnz;
  Integer column[div((size(colPtr, 1) - 1) * size(colPtr, 1), 2)];
  Integer j;
algorithm
  (lColPtr, lRowIdx, lnz) := factorPattern(colPtr, rowIdx);
  column := Sparse.entryColumns(lColPtr, size(column, 1));
  // One pivot or division per entry of L, and for each off-diagonal entry
  // L(j, m) one update per entry of column m at or below row j.
  nOps := lnz;
  for s in 1:size(column, 1) loop
    if s <= lnz then
      j := lRowIdx[s];
      if j <> column[s] and column[s] >= 1 and column[s] <= n then
        nOps := nOps + lColPtr[column[s] + 1] - s;
      end if;
    end if;
  end for;
  annotation(Documentation(info = "<html>
<p>The size <code>nOps</code> that
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.analyze\">analyze</a>
and <a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.factor\">factor</a>
take. It is <code>lnz</code> (one pivot or division per entry of
<code>L</code>) plus, for every off-diagonal entry <code>L(j, m)</code>, the
number of entries of column <code>m</code> at or below row <code>j</code>:
the multiply-subtract updates of a left-looking factorization. The numeric
factorization costs exactly <code>nOps</code> steps.</p>
<pre>Cholesky.operationCount({1, 3, 5, 7, 8}, {1, 4, 2, 4, 3, 4, 4})  // 10</pre>
</html>"));
end operationCount;
