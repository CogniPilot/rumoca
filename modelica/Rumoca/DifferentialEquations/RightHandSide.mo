// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
partial function RightHandSide "Derivative of the state at a trial point"
  input Real t(unit="s") "Trial time";
  input Real x[:] "Trial state";
  output Real dx[size(x, 1)] "Time derivatives in state order";
  annotation (Documentation(info="<html>
<p>Evaluate the model derivative at the supplied coordinate, even when a
trial step is later discarded. Return values in the same order as
<code>x</code>. Callers may evaluate the same coordinate more than once.
Keep the model's discrete configuration fixed within a smooth integration
interval.</p>
</html>"));
end RightHandSide;
