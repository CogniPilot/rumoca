// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
partial function EmbeddedTrial "One trial of an embedded method"
  input RightHandSide f;
  input Real t(unit="s");
  input Real x[:];
  input Real h(unit="s");
  output Real xNext[size(x,1)];
  output Real error[size(x,1)] "Higher-order estimate minus lower-order estimate";
  output Real dense[size(x,1),4] "Coefficients for interpolateStep";
end EmbeddedTrial;
