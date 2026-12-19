// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package Sparse "Compressed sparse column (CSC) matrices on a fixed pattern: products, transpose, assembly and LDL' factorization"
  annotation(Documentation(info = "<html>
<p>Functions for matrices whose nonzero pattern is known before the run and
stays fixed, as the pattern of a model Jacobian or a covariance does. The
pattern is plain data: Integer arrays in compressed sparse column (CSC)
form. Every function works on that given pattern; finding a pattern or a
fill-reducing ordering is not done here.</p>
<p>The design follows the split used by sparse direct solvers such as
<em>faer</em> and <em>QDLDL</em>: work that depends only on the pattern
(the <em>symbolic</em> phase) is done once, and the repeated numeric work
is a fixed loop over what it produced. See the
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.UsersGuide\">UsersGuide</a>
for the storage convention and the failure contract.</p>
<table>
<tr><th>Task</th><th>Function</th></tr>
<tr><td>Check a pattern</td><td><a href=\"modelica://Rumoca.LinearAlgebra.Sparse.isValid\">isValid</a></td></tr>
<tr><td>Matrix-vector product</td><td><a href=\"modelica://Rumoca.LinearAlgebra.Sparse.mulVec\">mulVec</a>, <a href=\"modelica://Rumoca.LinearAlgebra.Sparse.mulTransposeVec\">mulTransposeVec</a>, <a href=\"modelica://Rumoca.LinearAlgebra.Sparse.symmetricMulVec\">symmetricMulVec</a></td></tr>
<tr><td>Product with a dense matrix</td><td><a href=\"modelica://Rumoca.LinearAlgebra.Sparse.mulDense\">mulDense</a></td></tr>
<tr><td>Transpose</td><td><a href=\"modelica://Rumoca.LinearAlgebra.Sparse.transpose\">transpose</a></td></tr>
<tr><td>Fill values from triplets</td><td><a href=\"modelica://Rumoca.LinearAlgebra.Sparse.assemblyMap\">assemblyMap</a>, <a href=\"modelica://Rumoca.LinearAlgebra.Sparse.assemble\">assemble</a></td></tr>
<tr><td>Symmetric (quasi-)definite solve</td><td><a href=\"modelica://Rumoca.LinearAlgebra.Sparse.Cholesky\">Cholesky</a></td></tr>
</table>
</html>"));
end Sparse;
