within Rumoca.Control.Mpc;

// SPDX-License-Identifier: Apache-2.0

partial function PartialDynamics
  "Interface for the discrete-time prediction model x+ = f(x, u)"
  input Real state[:] "State at the start of the interval";
  input Real controlInput[:] "Control held over the interval";
  input Real samplePeriod(unit="s") "Interval length";
  output Real nextState[size(state, 1)] "State at the end of the interval";
  annotation(Documentation(info="<html>
<p>Implement one discrete transition from <code>state</code> using <code>controlInput</code>
held constant for <code>samplePeriod</code> seconds. Return a vector in the same order and
units as the input state. See
<a href=\"modelica://Rumoca.Control.Mpc.Test.doubleIntegratorStep\">doubleIntegratorStep</a>
for a two-state example.</p>
</html>"));
end PartialDynamics;
