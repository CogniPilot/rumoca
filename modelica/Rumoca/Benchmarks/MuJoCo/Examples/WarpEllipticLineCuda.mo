// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpEllipticLineCuda "Replay the shifted objective of one elliptic contact"
  function evaluate
    import Search = Rumoca.Benchmarks.MuJoCo.Warp.Cuda.DeviceLineSearch;
    input Real residual[6], direction[6], inverseRegularization[6], friction[5], muScale;
    input Integer dimension;
    input Real trialSteps[3];
    output Real quadratics[3, 3], atZero[3], trial[3, 3];
  protected
    Real mu;
  algorithm
    (quadratics, mu) := Search.prepareElliptic(residual, direction, inverseRegularization, friction, muScale, dimension);
    (atZero, trial) := Search.evaluateElliptic(quadratics, mu, trialSteps);
  end evaluate;

  input Real residual[6], direction[6], inverseRegularization[6], friction[5], muScale(start = 1);
  input Integer dimension(start = 3);
  input Real trialSteps[3];
  output Real quadratics[3, 3], atZero[3], trial[3, 3];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (quadratics, atZero, trial) = evaluate(sample(residual), sample(direction), sample(inverseRegularization),
      sample(friction), sample(muScale), sample(dimension), sample(trialSteps));
  end when;

  annotation(Documentation(info = "<html>
<p>Supply the residual and projected search direction of one prepared
elliptic contact, with its normal coordinate first. The rows of
<code>quadratics</code> are the three packed vectors stored in the Warp
line search's <code>quad</code> workspace. Each row of <code>trial</code>
uses the arithmetic of an individual Newton trial to report the cost
change, slope, and curvature for the supplied step.
The origin reports the unshifted cost and its derivatives.</p>
</html>"));
end WarpEllipticLineCuda;
