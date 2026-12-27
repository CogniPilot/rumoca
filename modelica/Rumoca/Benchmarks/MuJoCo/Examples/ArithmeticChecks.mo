// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model ArithmeticChecks "Check packed inertia, factorization, kinematics, and primal line search"
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;
  import Rumoca.Benchmarks.MuJoCo.Native.ConeLayout;
  import Rumoca.Benchmarks.MuJoCo.Native.LineSearch;
  import Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  import Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  import Rumoca.Benchmarks.MuJoCo.Warp.UpperCholesky;

  function changedHessian "Check entry, exit, zero products, and the inactive trailing axis"
    input Real initialMatrix[3, 3];
    output Boolean agrees;
  protected
    constant Real J[3, 3] = [2, -1, 99; 1, 3, 10; 0, 4, -5];
    constant Integer after[3] = {ConstraintState.Quadratic, ConstraintState.LinearNegative,
      ConstraintState.Quadratic};
    Real updated[3, 3], unchanged[3, 3];
  algorithm
    updated := NewtonArithmetic.updateHessian(initialMatrix, J, {2, 3, 1}, after, {1, 2, 3}, 3, 2);
    unchanged := NewtonArithmetic.updateHessian(updated, J, {2, 3, 1}, after, {1, 2, 3}, 0, 2);
    agrees := max(abs(updated - initialMatrix - [5, -13, 0; 0, -9, 0; 0, 0, 0])) < 1e-12
      and max(abs(unchanged - updated)) < 1e-12;
  end changedHessian;

  function mixedConeLine "Exercise one native four-contact run between scalar rows"
    output Boolean agrees;
  protected
    Integer layout[14], lineBatches[14], unilateralEnd, evaluations;
    Real alpha, improvement;
  algorithm
    (layout,,lineBatches,unilateralEnd) := ConeLayout.organize({0, 3, 0, 0, 3, 0, 0, 3, 0, 0, 3, 0, 0, 0}, 14, 1);
    (alpha, improvement, evaluations) := LineSearch.minimizeMixed(
      {1, 0, 1, 0, 0, 1, 0, 0, 1, 0, 0, 1, 0, -0.5}, {-1, 1, 0, 0, 1, 0, 0, 1, 0, 0, 1, 0, 0, -1},
      ones(14), ones(14), zeros(14), 1, 0, 14, unilateralEnd, layout, lineBatches,
      ones(14, 5), ones(14), 0, 1, 1e-12, 56);
    agrees := lineBatches[2] == 3 and abs(alpha - 5/12) < 1e-14
      and abs(improvement - 25/48) < 1e-14 and evaluations == 2;
  end mixedConeLine;

  constant Real A3[3, 3] = [
    4.0, 1.0, 1.0;
    1.0, 3.0, 0.5;
    1.0, 0.5, 2.0];
  constant Real b[3] = {1.0, -1.0, 3.0};
  constant Real tolerance = 1.0e-10;
  constant Integer word = NewtonArithmetic.massIndexRadix;
  Real packedProduct[3];
  Real upper[3, 3];
  Real upperSolution[3];
  Real position[4, 3];
  Real orientation[4, 4];
  Real anchor[3, 3];
  Real axis[3, 3];
  Real lineAlpha, lineImprovement;
  Integer lineEvaluations;
equation
  packedProduct = NewtonArithmetic.massProduct(
    {2, 3, 5}, {0, 2, 4, 4}, {0, word + 1, word, 2*word + 1}, {4, 7, 9});
  assert(packedProduct[1] == 29 and packedProduct[2] == 47 and packedProduct[3] == 0,
    "The packed product must decode both words and preserve an empty row");

  assert(changedHessian(A3), "Only changed quadratic rows contribute to the active upper triangle");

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
  assert(mixedConeLine(), "The line search must combine the scalar rows and the four-contact elliptic batch");
end ArithmeticChecks;
