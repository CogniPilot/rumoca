// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpDenseConjugateGradientCuda "MicroDuck prepared dense Warp conjugate-gradient replay"
  import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;

  function evaluateSolve "Solve one prepared constraint system with the reference inertia factor"
    import Rumoca.Benchmarks.MuJoCo.Warp.Cuda.ConjugateGradient;
    input Real mass[156], upper[21, 21], jacobian[16, 21];
    input Real smooth[21], smoothForce[21], previous[21];
    input Real aref[16], D[16], tolerance, lineTolerance;
    input Integer activeRows;
    input Integer iterationLimit = Layout.warpIterations;
    input Integer lineIterationLimit = Layout.warpLineIterations;
    output Real acceleration[21], force[16], generalizedForce[21];
    output Integer iterations;
    output Real massAcceleration[21];
  algorithm
    (acceleration, force, generalizedForce, iterations, massAcceleration) := ConjugateGradient.solve(
      mass, Layout.rowStart, Layout.massEntry, Layout.columns, Layout.diagonal, upper, jacobian,
      smooth, smoothForce, previous, aref, D, activeRows, tolerance, lineTolerance, iterationLimit, lineIterationLimit);
  end evaluateSolve;

  input Real mass[156], upper[21, 21], jacobian[16, 21];
  input Real smooth[21], smoothForce[21], previous[21];
  input Real aref[16], D[16], tolerance, lineTolerance;
  input Integer activeRows(start = 0);
  parameter Integer iterationLimit = Layout.warpIterations annotation(Evaluate = true);
  parameter Integer lineIterationLimit = Layout.warpLineIterations annotation(Evaluate = true);
  output Real acceleration[21], force[16], generalizedForce[21];
  output Integer iterations;
  output Real massAcceleration[21];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (acceleration, force, generalizedForce, iterations, massAcceleration) = evaluateSolve(
      sample(mass), sample(upper), sample(jacobian), sample(smooth), sample(smoothForce), sample(previous),
      sample(aref), sample(D), sample(tolerance), sample(lineTolerance), sample(activeRows), iterationLimit,
      lineIterationLimit);
  end when;

  annotation(Documentation(info = "<html>
<p>Use the prepared dense MuJoCo Warp inertia block, including its upper
Cholesky factor, and pyramidal constraint rows. The fixture publishes
the final acceleration and inertia product, constraint forces, and
iteration count for CUDA comparison.</p>
</html>"));
end WarpDenseConjugateGradientCuda;
