// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
partial function EmbeddedTrial "One trial of an embedded method"
  input RightHandSide f;
  input Real t(unit="s");
  input Real x[:];
  input Real h(unit="s");
  input Real firstDerivative[size(x,1)]=zeros(size(x,1)) "Optional derivative at the accepted state";
  input Boolean useFirstDerivative=false "Use the supplied derivative when retrying this state";
  output Real xNext[size(x,1)];
  output Real error[size(x,1)] "Higher-order estimate minus lower-order estimate";
  output Real dense[size(x,1),4] "Coefficients for interpolateStep";
  output Real endDerivative[size(x,1)] "Final stage evaluated at the higher-order endpoint";
  annotation (Documentation(info="<html>
<p>Compute one explicit embedded trial from the supplied initial derivative.
The error estimate is the difference between the two embedded formulas.
The caller controls retries and accepts or discards the endpoint.</p>
</html>"));
end EmbeddedTrial;
