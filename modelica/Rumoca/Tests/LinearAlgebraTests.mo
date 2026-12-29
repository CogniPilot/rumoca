within Rumoca.Tests;
model LinearAlgebraTests "Generic matrix sizes, success paths, and failure paths"
  constant Real tolerance = 1.0e-10;
  constant Real A1[1, 1] = [4.0];
  constant Real B1[1, 2] = [8.0, -4.0];
  constant Real A3[3, 3] = [
    4.0, 1.0, 1.0;
    1.0, 3.0, 0.5;
    1.0, 0.5, 2.0];
  constant Real B3[3, 2] = [
    1.0, 2.0;
    -1.0, 0.5;
    3.0, -2.0];
  constant Real A5[5, 5] = [
    5.0, 1.0, 0.0, 0.0, 0.0;
    1.0, 5.0, 1.0, 0.0, 0.0;
    0.0, 1.0, 5.0, 1.0, 0.0;
    0.0, 0.0, 1.0, 5.0, 1.0;
    0.0, 0.0, 0.0, 1.0, 5.0];
  constant Real B5[5, 3] = [
    1.0, 0.0, -1.0;
    2.0, 1.0, 0.0;
    3.0, 0.0, 1.0;
    4.0, -1.0, 0.0;
    5.0, 2.0, 1.0];
  constant Real indefinite[2, 2] = [1.0, 2.0; 2.0, 1.0];
  constant Real asymmetric[3, 3] = [
    1.0, 2.0, 3.0;
    4.0, 5.0, 6.0;
    7.0, 8.0, 9.0];
  constant Real exchange3[3, 3] = [
    0.0, 2.0, 1.0;
    1.0, 1.0, 1.0;
    3.0, 0.0, 2.0] "Zero leading pivot: elimination must exchange rows";
  constant Real shifted40[40, 40] = {{1.0 / (1 + abs(i - j))
    + (if j == mod(i, 40) + 1 then 3.0 else 0.0) for j in 1:40} for i in 1:40}
    "Dominant cyclic shift: every column pivots off the diagonal, across two
     32-row tiles and a padded border";
  constant Real B40[40, 2] = {{1.0 / i, (-1.0)^i} for i in 1:40};
  Real factors[5];
  Real pair[2];
  constant Real rotation[2] = LinearAlgebra.Transformations.jacobiRotation(1, 5, 2);
  constant Real rowA[2] = LinearAlgebra.Transformations.rotatePair({1, 2}, rotation);
  constant Real rowB[2] = LinearAlgebra.Transformations.rotatePair({0, 1}, rotation);
  constant Real axis[2] = LinearAlgebra.Transformations.householder(-3, 25);
  Real residual1;
  Real residual3;
  Real residual5;
  Real acceptedIndefinite;
  Real solveResidual1;
  Real solveResidual3;
  Real solveResidual40;
  Real acceptedSingular;
  Real acceptedScaled40;
  parameter Real overflowing = 1.0e300 "Squared at run time to make a NaN pivot; a literal would be folded at translation";
  Real acceptedNaN;
  Real symmetric3[3, 3];
  Real joseph[3, 3];
equation
  factors = LinearAlgebra.LU2.factor(indefinite);
  pair = LinearAlgebra.LU2.solve(factors, {time, 1.0});
  assert(LinearAlgebra.LU2.nonsingular(factors) and
    max(abs(indefinite * pair - {time, 1.0})) < tolerance,
    "Two by two factors must preserve a row exchange for every right hand side");
  assert(not LinearAlgebra.LU2.nonsingular(LinearAlgebra.LU2.factor([1.0, 2.0; 2.0, 4.0])),
    "Two by two factors must reject a zero second pivot");
  assert(abs(rowA[1]*rowA[2] + rowB[1]*rowB[2]) < tolerance and
    abs(rotation*rotation - 1) < tolerance, "Jacobi rotation must orthogonalize the columns");
  assert(axis[1] == -5 and abs(axis[2] - sqrt(80.0)) < tolerance,
    "The reflection must avoid cancellation at a negative leading entry");
  assert(LinearAlgebra.Transformations.eliminate(7, 2, 3) == 1, "Pivot update");
  residual1 = Tests.Assertions.spdResidual(A1, B1);
  residual3 = Tests.Assertions.spdResidual(A3, B3);
  residual5 = Tests.Assertions.spdResidual(A5, B5);
  acceptedIndefinite = Tests.Assertions.spdAccepted(indefinite);
  solveResidual1 = Tests.Assertions.solveResidual(A1, B1);
  solveResidual3 = Tests.Assertions.solveResidual(exchange3, B3);
  solveResidual40 = Tests.Assertions.solveResidual(shifted40, B40);
  acceptedSingular = Tests.Assertions.solveAccepted(asymmetric);
  acceptedScaled40 = Tests.Assertions.solveAccepted(5.0 * identity(40), 1.0);
  acceptedNaN = Tests.Assertions.solveNaNAccepted(overflowing);
  symmetric3 = LinearAlgebra.symmetrize(asymmetric);
  joseph = LinearAlgebra.josephUpdate(
    identity(3),
    identity(3),
    zeros(3, 2),
    identity(2));

  assert(acceptedIndefinite < 0.5, "solveSPD accepted an indefinite matrix");
  assert(solveResidual1 < tolerance, "solve 1x1 residual exceeded tolerance");
  assert(solveResidual3 < tolerance, "solve 3x3 row-exchange residual exceeded tolerance");
  assert(solveResidual40 < tolerance, "solve 40x40 two-tile residual exceeded tolerance");
  assert(acceptedSingular < 0.5, "solve accepted a singular matrix");
  assert(acceptedScaled40 > 0.5,
    "solve rejected the identity border's pivots against a tolerance above one");
  assert(acceptedNaN < 0.5, "solve accepted a NaN pivot");
  assert(residual1 < tolerance,
    "solveSPD 1x1 residual exceeded tolerance");
  assert(residual3 < tolerance,
    "solveSPD 3x3 residual exceeded tolerance");
  assert(residual5 < tolerance,
    "solveSPD 5x5 residual exceeded tolerance");
  assert(Tests.Assertions.maxAbsMatrix(symmetric3 - transpose(symmetric3)) < tolerance,
    "symmetrize did not return a symmetric matrix");
  assert(abs(symmetric3[1, 2] - 3.0) < tolerance,
    "symmetrize did not average opposing entries");
  assert(Tests.Assertions.maxAbsMatrix(joseph - identity(3)) < tolerance,
    "generic Joseph update returned an unexpected result");
end LinearAlgebraTests;
