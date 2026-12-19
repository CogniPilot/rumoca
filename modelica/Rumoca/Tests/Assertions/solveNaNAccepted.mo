within Rumoca.Tests.Assertions;
function solveNaNAccepted "Return one when a dense solve accepts a matrix whose first pivot is NaN"
  input Real big "A value whose square overflows to infinity";
  output Real accepted;
protected
  Real A[2, 2];
  Real X[2, 1];
  Real infinite;
  Boolean ok;
algorithm
  infinite := big * big;
  A := [infinite - infinite, 1.0; 1.0, 2.0];
  (X, ok) := LinearAlgebra.solve(A, ones(2, 1));
  accepted := if ok then 1.0 else 0.0;
end solveNaNAccepted;
