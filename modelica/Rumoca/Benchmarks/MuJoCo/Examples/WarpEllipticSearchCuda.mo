// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpEllipticSearchCuda "Replay the CUDA bracket search for a prepared elliptic contact"
  function evaluate
    import Search = Rumoca.Benchmarks.MuJoCo.Warp.Cuda.DeviceLineSearch;
    input Real massAcceleration[:], smoothForce[size(massAcceleration, 1)];
    input Real direction[size(massAcceleration, 1)], massDirection[size(massAcceleration, 1)];
    input Real residual[6], rowDirection[6], inverseRegularization[6], friction[5], muScale;
    input Real gradScale, decrement, directionSquared, inertiaScale, tolerance, lineTolerance;
    input Integer dimension, iterationLimit;
    input Boolean useNewton;
    output Real alpha, improvement;
    output Boolean exhausted;
  protected
    Real frictionRows[6, 5];
  algorithm
    frictionRows := zeros(6, 5);
    frictionRows[1, :] := friction;
    (alpha, improvement, exhausted) := Search.search(massAcceleration, smoothForce, direction, massDirection,
      residual, rowDirection, inverseRegularization, dimension, gradScale, decrement, directionSquared,
      inertiaScale, tolerance, lineTolerance, iterationLimit, useNewton,
      {dimension, 0, 0, 0, 0, 0}, frictionRows, muScale);
  end evaluate;

  parameter Integer coordinates(min = 1, max = 32) = 21 annotation(Evaluate = true);
  parameter Integer iterationLimit(min = 1) = 56 annotation(Evaluate = true);
  input Real massAcceleration[coordinates], smoothForce[coordinates];
  input Real direction[coordinates], massDirection[coordinates];
  input Real residual[6], rowDirection[6], inverseRegularization[6], friction[5], muScale(start = 1);
  input Real gradScale, decrement, directionSquared, inertiaScale, tolerance, lineTolerance;
  input Integer dimension(start = 3);
  input Boolean useNewton(start = true);
  output Real alpha, improvement;
  output Boolean exhausted;
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (alpha, improvement, exhausted) = evaluate(sample(massAcceleration), sample(smoothForce),
      sample(direction), sample(massDirection), sample(residual), sample(rowDirection), sample(inverseRegularization),
      sample(friction), sample(muScale), sample(gradScale), sample(decrement), sample(directionSquared),
      sample(inertiaScale), sample(tolerance), sample(lineTolerance), sample(dimension), iterationLimit, sample(useNewton));
  end when;

  annotation(Documentation(info = "<html>
<p>Supply the smooth terms, an elliptic contact, and the search ray from
the same solver iteration. Select the Newton initial step with
<code>useNewton</code>, or supply a preconditioned conjugate-gradient
search ray. The replay reports the chosen step and improvement.</p>
</html>"));
end WarpEllipticSearchCuda;
