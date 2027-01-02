within Rumoca;
package LinearAlgebra
  "Dense, banded and sparse matrix operations and factorizations"
  annotation(Documentation(info = "<html>
    <h4>Choose an operation</h4>
<p>Dimension-generic functions accept arrays whose extents follow their inputs.
Use matrix products and solves instead of forming explicit inverses.</p>
<table>
<tr><th>Task</th><th>Function</th></tr>
<tr><td>General square system</td><td><a href=\"modelica://Rumoca.LinearAlgebra.solve\">solve</a></td></tr>
<tr><td>Products with specified rounding order</td><td><a href=\"modelica://Rumoca.LinearAlgebra.FusedProducts\">FusedProducts</a></td></tr>
<tr><td>Fused Cholesky and repeated triangular solves</td><td><a href=\"modelica://Rumoca.LinearAlgebra.ColumnCholesky\">ColumnCholesky</a></td></tr>
<tr><td>Column-wise partial pivoting and repeated vector solves</td><td><a href=\"modelica://Rumoca.LinearAlgebra.ColumnLU\">ColumnLU</a></td></tr>
<tr><td>Check for a nonzero permutation of a square matrix</td><td><a href=\"modelica://Rumoca.LinearAlgebra.StructuralRank\">StructuralRank</a></td></tr>
<tr><td>Row reduction of an augmented system</td><td><a href=\"modelica://Rumoca.LinearAlgebra.reduceAugmented\">reduceAugmented</a></td></tr>
<tr><td>Column products and updates</td><td><a href=\"modelica://Rumoca.LinearAlgebra.ColumnOperations\">ColumnOperations</a></td></tr>
<tr><td>Pivoted Householder rank tests</td><td><a href=\"modelica://Rumoca.LinearAlgebra.ColumnQR\">ColumnQR</a></td></tr>
<tr><td>Row and column scaling with known error bounds</td><td><a href=\"modelica://Rumoca.LinearAlgebra.ColumnScaling\">ColumnScaling</a></td></tr>
<tr><td>Independent columns subject to priorities and error bounds</td><td><a href=\"modelica://Rumoca.LinearAlgebra.ColumnBasis\">ColumnBasis</a></td></tr>
<tr><td>Minimum-norm least squares and singular directions</td><td><a href=\"modelica://Rumoca.LinearAlgebra.ThinSVD\">ThinSVD</a></td></tr>
<tr><td>Positive-definite system with different diagonal scales</td><td><a href=\"modelica://Rumoca.LinearAlgebra.SymmetricMatrix.solveEquilibrated\">SymmetricMatrix.solveEquilibrated</a></td></tr>
<tr><td>Independent rows of a positive semidefinite matrix</td><td><a href=\"modelica://Rumoca.LinearAlgebra.SymmetricMatrix.independentRows\">SymmetricMatrix.independentRows</a></td></tr>
<tr><td>Symmetric system on a parent-ordered tree</td><td><a href=\"modelica://Rumoca.LinearAlgebra.Sparse.TreeLDL\">Sparse.TreeLDL</a></td></tr>
<tr><td>Repeated two by two solves</td><td><a href=\"modelica://Rumoca.LinearAlgebra.LU2\">LU2</a></td></tr>
<tr><td>Plane rotations and reflections</td><td><a href=\"modelica://Rumoca.LinearAlgebra.Transformations\">Transformations</a></td></tr>
<tr><td>Positive-definite system</td><td><a href=\"modelica://Rumoca.LinearAlgebra.solveSPD\">solveSPD</a></td></tr>
<tr><td>Single vector with known positive-definite input</td><td><a href=\"modelica://Rumoca.LinearAlgebra.SymmetricMatrix.solveDenseVector\">SymmetricMatrix.solveDenseVector</a></td></tr>
<tr><td>Covariance correction</td><td><a href=\"modelica://Rumoca.LinearAlgebra.josephUpdate\">josephUpdate</a></td></tr>
<tr><td>Covariance coordinate change</td><td><a href=\"modelica://Rumoca.LinearAlgebra.transformCovariance\">transformCovariance</a></td></tr>
<tr><td>Factor from noise-factor columns</td><td><a href=\"modelica://Rumoca.LinearAlgebra.covarianceRoot\">covarianceRoot</a></td></tr>
<tr><td>Sparse matrix on a fixed pattern</td><td><a href=\"modelica://Rumoca.LinearAlgebra.Sparse\">Sparse</a></td></tr>
</table>
<h4>Example</h4>
<p>With <code>Real solution[2,1]</code> and <code>Boolean accepted</code>, this
algorithm fragment solves two diagonal equations:</p>
<pre>(solution, accepted) := Rumoca.LinearAlgebra.solveSPD([2,0;0,4], [2;8]);</pre>
<p>The accepted result is {1,2} as a column. Always check the returned acceptance
flag before using a solve. Positive semidefinite and positive definite are
separate contracts; a rank-deficient covariance is not an invertible system.
Numerical acceptance depends on the precision executing the generated code.</p>
    </html>"));
end LinearAlgebra;
