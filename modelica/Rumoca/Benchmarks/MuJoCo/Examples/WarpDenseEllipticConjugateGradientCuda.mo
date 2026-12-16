// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpDenseEllipticConjugateGradientCuda "MicroDuck prepared Warp CG solve with elliptic contacts"
  import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;

  function evaluate
    import Cuda = Rumoca.Benchmarks.MuJoCo.Warp.Cuda;
    input Real mass[156], upper[21, 21], jacobian[16, 21];
    input Real smooth[21], smoothForce[21], previous[21], reference[16], inverseRegularization[16];
    input Real coneFriction[16, 5], muScale, tolerance, lineTolerance;
    input Integer activeRows, coneWidth[16], iterationLimit, sweepCapacity, lineIterationLimit;
    output Real acceleration[21], force[16], generalizedForce[21];
    output Integer iterations;
    output Real massAcceleration[21];
  algorithm
    (acceleration, force, generalizedForce, iterations, massAcceleration) := Cuda.ConjugateGradient.solve(
      mass, Layout.rowStart, Layout.massEntry, Layout.columns, Layout.diagonal, upper, jacobian,
      smooth, smoothForce, previous, reference, inverseRegularization, activeRows, tolerance, lineTolerance,
      iterationLimit, lineIterationLimit, coneWidth = coneWidth, coneFriction = coneFriction, muScale = muScale,
      sweepCapacity = sweepCapacity);
  end evaluate;

  parameter Integer sweepCapacity = Layout.warpIterations annotation(Evaluate = true);
  parameter Integer lineIterationLimit = Layout.warpLineIterations annotation(Evaluate = true);
  input Real mass[156], upper[21, 21], jacobian[16, 21];
  input Real smooth[21], smoothForce[21], previous[21], reference[16], inverseRegularization[16];
  input Real coneFriction[16, 5], muScale(start = 1), tolerance, lineTolerance;
  input Integer activeRows(start = 0), coneWidth[16](each start = 0), iterationLimit(start = sweepCapacity);
  output Real acceleration[21], force[16], generalizedForce[21];
  output Integer iterations;
  output Real massAcceleration[21];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (acceleration, force, generalizedForce, iterations, massAcceleration) = evaluate(sample(mass), sample(upper),
      sample(jacobian), sample(smooth), sample(smoothForce), sample(previous), sample(reference),
      sample(inverseRegularization), sample(coneFriction), sample(muScale), sample(tolerance), sample(lineTolerance),
      sample(activeRows), sample(coneWidth), sample(iterationLimit), sweepCapacity, lineIterationLimit);
  end when;

  annotation(Documentation(info = "<html>
<p>Replay prepared MicroDuck dynamics with the Warp dense inertia factor
and elliptic contact blocks. Set each normal row's <code>coneWidth</code>
to 3, 4, or 6 and supply its friction coefficients in the corresponding
row of <code>coneFriction</code>. Use zero widths at scalar and tangent
rows. Set <code>iterationLimit</code> to compare individual iterates.</p>
</html>"));
end WarpDenseEllipticConjugateGradientCuda;
