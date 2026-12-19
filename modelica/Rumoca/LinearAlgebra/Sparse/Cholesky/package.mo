// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra.Sparse;
package Cholesky "LDL' factorization of a sparse symmetric matrix on a fixed pattern"
  annotation(Documentation(info = "<html>
<p>Factors <code>A = L*D*transpose(L)</code> for a symmetric matrix stored
by its lower triangle (see the
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.UsersGuide\">UsersGuide</a>),
with <code>L</code> unit lower triangular and <code>D</code> diagonal. With
the default pivot signs it is a Cholesky factorization of a positive-definite
matrix; with negative signs on some columns it factors a quasi-definite
matrix such as the KKT matrix of an equality-constrained least-squares
problem, without pivoting.</p>
<h4>Use</h4>
<ol>
<li>Once per pattern, compute the sizes:
<code>lnz = Cholesky.nonzeroCount(colPtr, rowIdx)</code> and
<code>nOps = Cholesky.operationCount(colPtr, rowIdx)</code>. Write them as
parameters (array sizes must be known when the model is translated).</li>
<li>Once per pattern, run
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.analyze\">analyze</a>:
it returns the pattern of <code>L</code>, where each entry of
<code>A</code> lands in it, and the elimination schedule.</li>
<li>For each new set of values, call
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.factor\">factor</a>
and then
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky.solve\">solve</a>.
Check <code>ok</code>.</li>
</ol>
<p>The numeric factorization is a single loop over the schedule, so its
cost is exactly <code>nOps</code> steps whatever the values are. The
symbolic functions bound every walk over the elimination tree by the
dimension <code>n</code>.</p>
<p>The ordering of the unknowns is the caller's: reorder rows and columns
before building the pattern to reduce fill (for example by approximate
minimum degree, computed outside the model).</p>
<p>See <a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Examples.PoissonSolve\">Examples.PoissonSolve</a>.</p>
</html>"));
end Cholesky;
