// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function shiftedResidual "Residual of an implicit ODE stage"
  input Real candidate[:];
  input Real base[size(candidate,1)];
  input Real rate[size(candidate,1)];
  input Real scale;
  output Real residual[size(candidate,1)];
algorithm
  residual := (candidate-base) - scale*rate;
  annotation (Documentation(info="<html>
<p>Form the stage residual
<code>candidate - base - scale*rate</code>. Use the same coordinate order
for the candidate, base state, and derivative.</p>
</html>"));
end shiftedResidual;
