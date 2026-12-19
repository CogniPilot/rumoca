// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
package UsersGuide "User's Guide"
  annotation(Documentation(info = "<html>
<h4>Who calls this package</h4>
<p>Rumoca is designed to stay tensor-native until it renders code for a
target: the compiler will find the zero pattern of each operation and
choose, per region and per target, whether to compute it densely or on that
pattern, lowering the sparse choices to this package (planned; SPEC_0055).
Until then, call this package directly when you know the pattern.</p>
<h4>Storage</h4>
<p>A matrix with <code>nRows</code> rows and <code>nCols</code> columns
holding <code>nnz</code> stored entries is three arrays, all one-based:</p>
<ul>
<li><code>colPtr[nCols + 1]</code>: column <code>j</code> holds entries
<code>colPtr[j]</code> to <code>colPtr[j + 1] - 1</code>, so
<code>colPtr[1] = 1</code>, <code>colPtr[nCols + 1] = nnz + 1</code>, and
<code>colPtr</code> never decreases (an empty column has
<code>colPtr[j] = colPtr[j + 1]</code>);</li>
<li><code>rowIdx[nnz]</code>: the row of each entry, strictly increasing
within a column and between 1 and <code>nRows</code>;</li>
<li><code>values[nnz]</code>: the value of each entry.</li>
</ul>
<p>For example, the 3x3 matrix <code>[4, 0, 1; 2, 5, 0; 0, 0, 6]</code> is
<code>colPtr = {1, 3, 4, 6}</code>, <code>rowIdx = {1, 2, 2, 1, 3}</code>,
<code>values = {4, 2, 5, 1, 6}</code>.
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.isValid\">isValid</a>
checks a pattern. A stored entry may hold the value zero; the pattern says
which entries <em>may</em> be nonzero.</p>
<p>A symmetric matrix passed to
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky\">Cholesky</a> or
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.symmetricMulVec\">symmetricMulVec</a>
stores its <em>lower</em> triangle, diagonal included: every row index in
column <code>j</code> is at least <code>j</code>.</p>
<h4>Fixed patterns and sizes</h4>
<p>Array sizes in Modelica follow the inputs, so a size that depends on the
pattern (the stored entries of a Cholesky factor, the length of its
elimination schedule) is an input. Functions such as
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.nonzeroCount\">Cholesky.nonzeroCount</a>
compute those sizes from the pattern; state the result as a parameter (or
let the compiler supply it) and pass it to the function that needs it.</p>
<p>Loops run over stored entries with fixed trip counts. The symbolic
functions bound every walk over the elimination tree by the matrix
dimension, so each call has a worst-case cost known from its sizes.</p>
<h4>Failure contract</h4>
<p>No function asserts on numerical data. A result that cannot be trusted
comes with a <code>false</code> flag (<code>valid</code> or
<code>ok</code>) and stays finite where the operation allows it, as in the
rest of <a href=\"modelica://Rumoca.LinearAlgebra\">LinearAlgebra</a>.
Check the flag before using the result.</p>
<h4>Precision and targets</h4>
<p>Products keep the term order of the dense product restricted to the
stored entries, so a product of finite values equals the dense product
exactly when every unstored entry is zero.</p>
<p>The functions index arrays through the pattern
(<code>y[rowIdx[p]]</code>). Simulation accepts this. Generated embedded C
(the GALEC-derived targets) does not yet: it admits a computed index only
when it can prove its range, and it does not yet use the range checks these
functions make before each access.</p>
<h4>References</h4>
<ul>
<li>T. A. Davis, <em>Direct Methods for Sparse Linear Systems</em>, SIAM,
2006 (elimination tree, row patterns, up- and left-looking
Cholesky).</li>
<li>J. W. H. Liu, The role of elimination trees in sparse factorization,
<em>SIAM J. Matrix Anal. Appl.</em> 11(1), 1990.</li>
<li>G. Stellato et al., OSQP and its QDLDL factorization (quasi-definite
LDL' with dynamic regularization).</li>
<li>S. El Kazdadi, <em>faer</em> 0.24, sparse module (symbolic/numeric
split, assembly map).</li>
</ul>
</html>"));
end UsersGuide;
