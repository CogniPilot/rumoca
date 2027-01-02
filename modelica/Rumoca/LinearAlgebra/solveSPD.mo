within Rumoca.LinearAlgebra;
function solveSPD
  "Solve A*X=B for symmetric positive-definite A using Cholesky"
  input Real A[:, size(A, 1)] "Symmetric positive-definite system matrix";
  input Real B[size(A, 1), :] "One or more right-hand sides";
  input Real relativeTolerance = 0.0
    "Optional extra floor on the Cholesky pivot threshold relative to the
     largest input diagonal; the working-precision term always applies";
  output Real X[size(B, 1), size(B, 2)] "Solution";
  output Boolean ok "False when A is not numerically positive definite";
algorithm
  (X, ok) := SymmetricMatrix.solveMatrix(
    SymmetricMatrix.packSymmetrized(A), B, relativeTolerance);
  annotation(Documentation(info="<html>
<p>Supply a symmetric positive-definite matrix and one column of <code>B</code> per
right-hand side. The implementation symmetrizes the input before factoring it. The
returned <code>ok</code> therefore cannot serve as a symmetry test. A zero relative
tolerance still includes the working-precision threshold.</p>
<p>For <code>A = [2,0;0,4]</code> and <code>B = [2;8]</code>, expect <code>ok =
true</code> and <code>X = [1;2]</code>. Check the flag before evaluating the residual
<code>A*X - B</code>.</p>
</html>"));
end solveSPD;
