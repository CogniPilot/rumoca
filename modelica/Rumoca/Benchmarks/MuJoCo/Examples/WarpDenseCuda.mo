// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpDenseCuda "MicroDuck prepared dense Newton replay"
  import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;

  function evaluateSolve "Solve one prepared MicroDuck constraint system"
    import Rumoca.Benchmarks.MuJoCo.Warp.Cuda;
    input Real mass[156], jacobian[16, 24], smooth[21], smoothForce[21], previous[21];
    input Real aref[16], D[16], tolerance, lineTolerance;
    input Integer activeRows;
    input Integer iterationLimit = Layout.warpIterations;
    input Integer sweepCapacity = iterationLimit;
    input Integer equalities = 0, frictionRows = 0;
    input Real frictionLoss[16] = zeros(16);
    output Real acceleration[21], force[16], generalizedForce[21];
    output Integer iterations;
    output Real massAcceleration[21];
  algorithm
    // Warp uses up to 16 constraint rows per tile. This fixture has one full tile.
    (acceleration, force, generalizedForce, iterations, massAcceleration) := Cuda.solve(
      mass, Layout.rowStart, Layout.massEntry, Layout.columns, Layout.massRow, Layout.massColumn,
      Layout.diagonal, jacobian,
      smooth, smoothForce, previous, aref, D, activeRows, size(jacobian, 1), tolerance, lineTolerance,
      iterationLimit, Layout.warpLineIterations, equalities = equalities, frictionRows = frictionRows,
      frictionLoss = frictionLoss, sweepCapacity = sweepCapacity);
  end evaluateSolve;

  parameter Integer sweepCapacity = Layout.warpIterations annotation(Evaluate = true);
  input Real mass[156], jacobian[16, 24], smooth[21], smoothForce[21], previous[21];
  input Real aref[16], D[16], tolerance, lineTolerance;
  input Integer activeRows(start = 0), iterationLimit(start = sweepCapacity);
  input Integer equalities(start = 0), frictionRows(start = 0);
  input Real frictionLoss[16](each start = 0);
  output Real acceleration[21], force[16], generalizedForce[21];
  output Integer iterations;
  output Real massAcceleration[21];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (acceleration, force, generalizedForce, iterations, massAcceleration) = evaluateSolve(
      sample(mass), sample(jacobian), sample(smooth), sample(smoothForce), sample(previous),
      sample(aref), sample(D), sample(tolerance), sample(lineTolerance), sample(activeRows), sample(iterationLimit),
      sweepCapacity, sample(equalities), sample(frictionRows), sample(frictionLoss));
  end when;
end WarpDenseCuda;
