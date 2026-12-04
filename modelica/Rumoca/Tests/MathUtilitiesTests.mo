within Rumoca.Tests;
model MathUtilitiesTests "One vector norm for every size, and the principal angle"
  constant Real tolerance = 1.0e-12;
equation
  assert(abs(MathUtilities.norm({-2.0}) - 2.0) < tolerance, "norm of a 1-vector");
  assert(abs(MathUtilities.norm({3.0, 4.0}) - 5.0) < tolerance, "norm of a 2-vector");
  assert(abs(MathUtilities.norm({1.0, 2.0, 2.0}) - 3.0) < tolerance, "norm of a 3-vector");
  assert(abs(MathUtilities.norm({1.0, 1.0, 1.0, 1.0}) - 2.0) < tolerance, "norm of a 4-vector");
  assert(abs(MathUtilities.wrapAngle(1.5 * Modelica.Constants.pi) + 0.5 * Modelica.Constants.pi)
    < tolerance, "an angle past pi wraps to its negative principal value");
  assert(abs(MathUtilities.wrapAngle(-2.5 * Modelica.Constants.pi) + 0.5 * Modelica.Constants.pi)
    < tolerance, "an angle below -pi wraps into the principal interval");
end MathUtilitiesTests;
