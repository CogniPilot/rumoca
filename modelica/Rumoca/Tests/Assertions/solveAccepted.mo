within Rumoca.Tests.Assertions;
function solveAccepted "Return one when a dense solve is accepted, zero otherwise"
  input Real A[:, size(A, 1)];
  input Real pivotTolerance = 1.0e-12;
  output Real accepted;
protected
  Real X[size(A, 1), 1];
  Boolean ok;
algorithm
  (X, ok) := LinearAlgebra.solve(A, ones(size(A, 1), 1), pivotTolerance);
  accepted := if ok then 1.0 else 0.0;
  annotation(Documentation(info="<html>
<p>The test uses a column of ones as the right-hand side and a default pivot tolerance of
1e−12. A return value of 1 records acceptance. Check
<a href=\"modelica://Rumoca.Tests.Assertions.solveResidual\">solveResidual</a> separately for
accuracy.</p>
</html>"));
end solveAccepted;
