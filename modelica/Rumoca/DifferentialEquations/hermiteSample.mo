// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function hermiteSample "Cubic Hermite value and time derivative at the same point"
  input Real x[:], xNext[size(x,1)];
  input Real first[size(x,1)], last[size(x,1)], h(unit="s");
  input Real theta "Fraction of the step";
  output Real value[size(x,1)], rate[size(x,1)];
protected
  Real slope[size(x,1)];
algorithm
  slope := (xNext-x)/h;
  value := x + h*theta*(slope + (1-theta)*((1-theta)*(first-slope) + theta*(slope-last)));
  rate := (1-theta)*first + theta*last
    + 3*theta*(1-theta)*(2*slope - first - last);
end hermiteSample;
