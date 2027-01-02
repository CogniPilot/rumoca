within Rumoca.Control.Mpc.Test;

// SPDX-License-Identifier: Apache-2.0

function doubleIntegratorStep
  "Exact zero-order-hold discretization of a double integrator"
  extends Control.Mpc.PartialDynamics;
algorithm
  nextState := {
    state[1] + samplePeriod * state[2]
      + 0.5 * samplePeriod * samplePeriod * controlInput[1],
    state[2] + samplePeriod * controlInput[1]};
  annotation(Documentation(info="<html>
<p>The state holds position in metres and velocity in m/s. Hold one acceleration in m/s²
constant for the sample period. For example, <code>doubleIntegratorStep({0, 0}, {2},
0.5)</code> gives <code>{0.25, 1}</code>.</p>
</html>"));
end doubleIntegratorStep;
