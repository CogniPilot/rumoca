// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpDenseCuda "MicroDuck prepared dense Newton replay"
  function evaluateSolve "Solve one prepared MicroDuck constraint system"
    import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
    input Real mass[156], jacobian[16, 24], smooth[21], smoothForce[21], previous[21];
    input Real aref[16], D[16], tolerance, lineTolerance;
    input Integer activeRows;
    output Real acceleration[21], force[16], generalizedForce[21];
    output Integer iterations;
    output Real massAcceleration[21];
  algorithm
    // Warp uses up to 16 constraint rows per tile. This fixture has one full tile.
    (acceleration, force, generalizedForce, iterations, massAcceleration) := Rumoca.Benchmarks.MuJoCo.Warp.Cuda.solve(
      mass, Layout.rowStart, Layout.massEntry, Layout.columns, Layout.massRow, Layout.massColumn,
      Layout.diagonal, jacobian,
      smooth, smoothForce, previous, aref, D, activeRows, size(jacobian, 1), tolerance, lineTolerance,
      Layout.warpIterations, Layout.warpLineIterations);
  end evaluateSolve;

  input Real mass[156], jacobian[16, 24], smooth[21], smoothForce[21], previous[21];
  input Real aref[16], D[16], tolerance, lineTolerance;
  input Integer activeRows(start = 0);
  output Real acceleration[21], force[16], generalizedForce[21];
  output Integer iterations;
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (acceleration, force, generalizedForce, iterations) = evaluateSolve(
      sample(mass), sample(jacobian), sample(smooth), sample(smoothForce), sample(previous),
      sample(aref), sample(D), sample(tolerance), sample(lineTolerance), sample(activeRows));
  end when;
end WarpDenseCuda;
