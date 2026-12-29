// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package Sparse "Fixed-pattern sparse operations, tree factors and pivoted LU"
  annotation(Documentation(info = "<html>
<p>Functions for matrices whose nonzero pattern is known before the run and
stays fixed, as the pattern of a model Jacobian or a covariance does. The
pattern uses Integer arrays in compressed sparse column (CSC) form.
The <a href=\"modelica://Rumoca.LinearAlgebra.Sparse.TreeLDL\">TreeLDL</a>
package uses packed rows along ancestor chains for parent-ordered trees.
<a href=\"modelica://Rumoca.LinearAlgebra.Sparse.SymmetricProjection\">SymmetricProjection</a>
reduces a symmetric system under a scaled coordinate map.</p>
<p>The design follows the split used by sparse direct solvers such as
<em>QDLDL</em>. The <em>symbolic</em> phase can reuse work that depends
only on the pattern. The numeric phase uses the current coefficients and,
for general LU, chooses pivot rows and records fill. See the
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
<tr><td>General square solve</td><td><a href=\"modelica://Rumoca.LinearAlgebra.Sparse.LU\">LU</a></td></tr>
<tr><td>Leaf-first tree solve</td><td><a href=\"modelica://Rumoca.LinearAlgebra.Sparse.TreeLDL\">TreeLDL</a></td></tr>
</table>
</html>"));
end Sparse;
