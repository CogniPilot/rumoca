within Rumoca.Tests.Assertions;
function spdResidual "Maximum residual of a successful SPD solve"
  input Real A[:, size(A, 1)];
  input Real B[size(A, 1), :];
  output Real residual;
protected
  Real X[size(B, 1), size(B, 2)];
  Boolean ok;
algorithm
  (X, ok) := LinearAlgebra.solveSPD(A, B);
  assert(ok, "solveSPD rejected a positive-definite test matrix");
  residual := Tests.Assertions.maxAbsMatrix(A * X - B);
  annotation(Documentation(info="<html>
<p>Use a symmetric positive-definite matrix and a matrix of right-hand sides. A rejected solve
raises an assertion. The result is the maximum absolute residual across all rows and
columns.</p>
</html>"));
end spdResidual;
