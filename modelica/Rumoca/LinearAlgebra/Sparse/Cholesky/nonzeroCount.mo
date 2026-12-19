// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse.Cholesky;
function nonzeroCount "Number of stored entries of the factor L, diagonal included"
  input Integer colPtr[:] "Column starts of the lower triangle";
  input Integer rowIdx[:] "Row of each stored entry, at least its column";
  output Integer lnz "Stored entries of L";
protected
  Integer lColPtr[size(colPtr, 1)];
  Integer lRowIdx[div((size(colPtr, 1) - 1) * size(colPtr, 1), 2)];
algorithm
  (lColPtr, lRowIdx, lnz) := factorPattern(colPtr, rowIdx);
  annotation(Documentation(info = "<html>
<p>The size <code>lnz</code> that
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.analyze\">analyze</a>,
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.factor\">factor</a>
and <a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.solve\">solve</a>
take. It counts the entries of <code>A</code>'s lower triangle plus the
fill the elimination creates.</p>
<pre>Cholesky.nonzeroCount({1, 3, 5, 7, 8}, {1, 4, 2, 4, 3, 4, 4})  // 7 (arrow, last column coupled)
Cholesky.nonzeroCount({1, 4, 5, 6, 7}, {1, 2, 3, 2, 3, 4})        // 7 (first column coupled: one fill)</pre>
</html>"));
end nonzeroCount;
