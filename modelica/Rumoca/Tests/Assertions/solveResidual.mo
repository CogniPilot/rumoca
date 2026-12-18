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
end solveResidual;
