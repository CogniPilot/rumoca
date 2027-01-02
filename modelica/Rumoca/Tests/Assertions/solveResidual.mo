within Rumoca.Tests.Assertions;
function solveResidual "Maximum residual of a successful dense solve"
  input Real A[:, size(A, 1)];
  input Real B[size(A, 1), :];
  output Real residual;
protected
  Real X[size(B, 1), size(B, 2)];
  Boolean ok;
algorithm
  (X, ok) := LinearAlgebra.solve(A, B);
  assert(ok, "solve rejected a nonsingular test matrix");
  residual := Tests.Assertions.maxAbsMatrix(A * X - B);
  annotation(Documentation(info="<html>
<p>Supply a square matrix A and one right-hand side per column of B. The function requires the
solve to succeed and returns the largest absolute entry of <code>A*X-B</code>. The residual is
unscaled.</p>
</html>"));
end solveResidual;
