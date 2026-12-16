// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpDenseEllipticNewtonCuda "MicroDuck prepared Warp Newton solve with elliptic contacts"
  import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;

  function evaluate
    import Cuda = Rumoca.Benchmarks.MuJoCo.Warp.Cuda;
    input Real mass[156], jacobian[16, 24];
    input Real smooth[21], smoothForce[21], previous[21], reference[16], inverseRegularization[16];
    input Real coneFriction[16, 5], muScale, tolerance, lineTolerance, frictionLoss[16];
    input Integer activeRows, coneWidth[16], iterationLimit, sweepCapacity, lineIterationLimit, rowTileWidth;
    input Integer equalities, frictionRows;
    output Real acceleration[21], force[16], generalizedForce[21];
    output Integer iterations;
    output Real massAcceleration[21];
  algorithm
    (acceleration, force, generalizedForce, iterations, massAcceleration) := Cuda.solveElliptic(
      mass, Layout.rowStart, Layout.massEntry, Layout.columns, Layout.massRow, Layout.massColumn,
      Layout.diagonal, jacobian, smooth, smoothForce, previous, reference, inverseRegularization,
      activeRows, rowTileWidth, tolerance, lineTolerance, iterationLimit, lineIterationLimit,
      coneWidth = coneWidth, coneFriction = coneFriction, muScale = muScale, sweepCapacity = sweepCapacity,
      equalities = equalities, frictionRows = frictionRows, frictionLoss = frictionLoss);
  end evaluate;

  parameter Integer sweepCapacity = Layout.warpIterations annotation(Evaluate = true);
  parameter Integer lineIterationLimit = Layout.warpLineIterations annotation(Evaluate = true);
  parameter Integer rowTileWidth(min = 1, max = 16) = 8 annotation(Evaluate = true);
  input Real mass[156], jacobian[16, 24];
  input Real smooth[21], smoothForce[21], previous[21], reference[16], inverseRegularization[16];
  input Real coneFriction[16, 5], muScale(start = 1), tolerance, lineTolerance;
  input Integer activeRows(start = 0), coneWidth[16](each start = 0), iterationLimit(start = sweepCapacity);
  input Integer equalities(start = 0), frictionRows(start = 0);
  input Real frictionLoss[16](each start = 0);
  output Real acceleration[21], force[16], generalizedForce[21];
  output Integer iterations;
  output Real massAcceleration[21];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (acceleration, force, generalizedForce, iterations, massAcceleration) = evaluate(sample(mass),
      sample(jacobian), sample(smooth), sample(smoothForce), sample(previous), sample(reference),
      sample(inverseRegularization), sample(coneFriction), sample(muScale), sample(tolerance), sample(lineTolerance),
      sample(frictionLoss), sample(activeRows), sample(coneWidth), sample(iterationLimit), sweepCapacity,
      lineIterationLimit, rowTileWidth, sample(equalities), sample(frictionRows));
  end when;

  annotation(Documentation(info = "<html>
<p>Replay prepared MicroDuck dynamics with the Warp dense Newton solver.
Set each elliptic contact's normal row width to 3, 4, or 6 and supply
its friction coefficients on that row. The Newton Hessian is rebuilt
from the current cone curvature on every iteration. Set
<code>iterationLimit</code> to compare individual iterates.</p>
</html>"));
end WarpDenseEllipticNewtonCuda;
