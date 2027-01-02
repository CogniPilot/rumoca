within Rumoca.Control;

// SPDX-License-Identifier: Apache-2.0

record PidCoefficients
  "Coefficients elaborated once before the embedded PID transition runs"
  Real derivativeWeight(min=0.0, max=1.0);
  Real trackingCoefficient(min=0.0, max=1.0);
  annotation(Documentation(info="<html>
<p>Use the same sample period as the PID parameters. A derivative weight of 1 selects the raw
error difference per second. The tracking coefficient scales the correction from the previous
applied command to the current unconstrained demand.</p>
</html>"));
end PidCoefficients;
