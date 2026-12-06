// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function bogackiShampineTrial "Bogacki-Shampine 3(2) endpoint and cubic Hermite extension"
  extends EmbeddedTrial;
protected
  Real k1[size(x,1)];
  Real k2[size(x,1)];
  Real k3[size(x,1)];
  Real k4[size(x,1)];
  Real slope[size(x,1)];
  Real lower[size(x,1)];
algorithm
  k1 := f(t,x);
  k2 := f(t + h/2,x + (h/2)*k1);
  k3 := f(t + h*(3/4),x + (h*(3/4))*k2);
  slope := (2/9)*k1 + (1/3)*k2 + (4/9)*k3;
  xNext := x + h*slope;
  k4 := f(t + h,xNext);
  lower := x + h*((7/24)*k1 + (1/4)*k2 + (1/3)*k3 + (1/8)*k4);
  error := xNext - lower;
  for i in 1:size(x,1) loop
    dense[i,1] := slope[i];
    dense[i,2] := k1[i] - slope[i];
    dense[i,3] := slope[i] - k4[i] - dense[i,2];
    dense[i,4] := 0;
  end for;
  annotation(Inline=true, Documentation(info="<html><p>Bogacki and Shampine (1989),
    <a href=\"https://doi.org/10.1016/0893-9659(89)90079-7\">A 3(2) pair of Runge-Kutta formulas</a>.</p></html>"));
end bogackiShampineTrial;
