// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpDenseLineSearchCuda "Replay a prepared Warp line search over a dense constraint system"
  import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
  import Search = Rumoca.Benchmarks.MuJoCo.Warp.Cuda.DeviceLineSearch;

  parameter Integer coordinates(min = 1, max = 32) = 21 annotation(Evaluate = true);
  parameter Integer rows(min = 1) = 16 annotation(Evaluate = true);
  parameter Integer lineIterationLimit(min = 1) = Layout.warpLineIterations annotation(Evaluate = true);
  parameter Boolean elliptic = true "Use the elliptic contact line search" annotation(Evaluate = true);
  input Real massAcceleration[coordinates], smoothForce[coordinates], direction[coordinates], massDirection[coordinates];
  input Real residual[rows], rowDirection[rows], inverseRegularization[rows];
  input Real frictionLoss[rows](each start = 0), coneFriction[rows, 5](each start = 0), muScale(start = 1);
  input Real gradScale(start = 1), decrement, directionSquared, inertiaScale(start = 1), tolerance, lineTolerance;
  input Integer activeRows(start = 0), equalities(start = 0), frictionRows(start = 0), coneWidth[rows](each start = 0);
  input Boolean useNewton(start = false);
  output Real alpha, improvement;
  output Boolean exhausted;
protected
  final parameter Integer coneRows = if elliptic then rows else 0 annotation(Evaluate = true);
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (alpha, improvement, exhausted) = Search.search(
      sample(massAcceleration), sample(smoothForce), sample(direction), sample(massDirection),
      sample(residual), sample(rowDirection), sample(inverseRegularization), sample(activeRows),
      sample(gradScale), sample(decrement), sample(directionSquared), sample(inertiaScale), sample(tolerance),
      sample(lineTolerance), lineIterationLimit, sample(useNewton), sample(coneWidth[1:coneRows]),
      sample(coneFriction[1:coneRows, :]), sample(muScale), sample(equalities), sample(frictionRows), sample(frictionLoss));
  end when;

  annotation(Documentation(info = "<html>
<p>Supply the smooth terms, prepared constraint rows, and search ray from
one reference iteration. Put equalities and dry friction first and give
the row counts in <code>equalities</code> and <code>frictionRows</code>.
For elliptic cones, enter the width and friction coefficients at the normal
row. Set <code>elliptic = false</code> for pyramidal contact. The outputs
give the accepted step, improvement, and exhaustion flag.</p>
</html>"));
end WarpDenseLineSearchCuda;
