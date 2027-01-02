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
  annotation(Documentation(info="<html>
<p>Supply a magnitude whose square overflows to infinity in the arithmetic under test.
Subtracting that product from itself creates a NaN pivot. Zero means the solver rejected the
input. This fixture depends on the runtime’s floating-point exception behavior.</p>
</html>"));
end solveNaNAccepted;
