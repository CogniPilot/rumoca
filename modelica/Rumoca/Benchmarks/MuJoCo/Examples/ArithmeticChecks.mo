// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model ArithmeticChecks "Check factorization, kinematics, and primal line search"
  import Rumoca.Benchmarks.MuJoCo.Native.LineSearch;
  import Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  import Rumoca.Benchmarks.MuJoCo.Warp.UpperCholesky;

  constant Real A3[3, 3] = [
    4.0, 1.0, 1.0;
    1.0, 3.0, 0.5;
    1.0, 0.5, 2.0];
  constant Real b[3] = {1.0, -1.0, 3.0};
  constant Real tolerance = 1.0e-10;
  Real upper[3, 3];
  Real upperSolution[3];
  Real position[4, 3];
  Real orientation[4, 4];
  Real anchor[3, 3];
  Real axis[3, 3];
  Real lineAlpha, lineImprovement;
  Integer lineEvaluations;
equation
  upper = UpperCholesky.factor([4.0, 1.0, 1.0; -99.0, 3.0, 0.5; -99.0, -99.0, 2.0]);
  upperSolution = UpperCholesky.solveFactored(upper, b);
  assert(max(abs(transpose(upper) * upper - A3)) < tolerance
    and upper[2, 1] == 0 and upper[3, 1] == 0 and upper[3, 2] == 0,
    "Upper Cholesky must use only the upper triangle and reconstruct the SPD matrix");
  assert(max(abs(A3 * upperSolution - b)) < tolerance,
    "Upper Cholesky substitutions must solve the original system");

  (position, orientation, anchor, axis) = QuaternionKinematics.worldFrames(
    {1, 2, 3, 2, 0, 0, 0, acos(0), time}, cat(1, zeros(8), {time}),
    {1, 1, 2, 2}, {1, 1, 2, 3}, {0, 1, 1, 1}, {0, 3, 3}, {1, 8, 9},
    {{0, 0, 0}, {0, 0, 0}, {2, 0, 0}, {0, 2, 0}},
    {{1, 0, 0, 0}, {1, 0, 0, 0}, {1, 0, 0, 0}, {1, 0, 0, 0}},
    {{0, 0, 0}, {0.5, 0, 0}, {0, 0, 0}}, {{0, 0, 1}, {0, 0, 1}, {0, 1, 0}});
  assert(max(abs(position[3, :] - {3.5, 1.5, 3})) < 1e-12,
    "Rotating about an offset hinge must move the body origin");
  assert(max(abs(anchor[2, :] - {3.5, 2, 3})) < 1e-12,
    "The hinge anchor must be preserved during rotation");
  assert(max(abs(position[4, :] - {1, 4, 3})) < 1e-12 and
    max(abs(axis[3, :] - {0, 1, 0})) < 1e-12,
    "A sibling hinge must use the free root frame and its own reference angle");

  (lineAlpha, lineImprovement, lineEvaluations) = LineSearch.minimize({1, -2, -3}, {-1, 1, 1},
    {1, 1, 1}, 0, 1, 1e-12, 56, equalities = 1, frictionRows = 1, regularization = {1, 1, 1},
    frictionLoss = {0, 1, 0});
  assert(abs(lineAlpha - 1.2) < 1e-14 and abs(lineImprovement - 3.1) < 1e-14 and lineEvaluations == 3,
    "The line search must fold the equality and cross the dry-friction bound before accepting the step");
end ArithmeticChecks;
