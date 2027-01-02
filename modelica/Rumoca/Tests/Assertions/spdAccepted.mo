within Rumoca.Tests.Assertions;
function spdAccepted "Return one when an SPD solve is accepted, zero otherwise"
  input Real A[:, size(A, 1)];
  output Real accepted;
protected
  Real X[size(A, 1), 1];
  Boolean ok;
algorithm
  (X, ok) := LinearAlgebra.solveSPD(A, ones(size(A, 1), 1));
  accepted := if ok then 1.0 else 0.0;
  annotation(Documentation(info="<html>
<p>Use this numerical flag to test whether a symmetric positive-definite solve accepts the
supplied square matrix with a right-hand side of ones. A rejected solve returns zero.</p>
</html>"));
end spdAccepted;
