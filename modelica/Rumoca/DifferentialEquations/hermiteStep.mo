// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function hermiteStep "Cubic continuous extension matching the accepted endpoints and derivatives"
  input Real x[:], xNext[size(x,1)];
  input Real first[size(x,1)], last[size(x,1)], h(unit="s");
  output Real dense[size(x,1),4];
algorithm
  dense[:,1] := (xNext-x)/h;
  dense[:,2] := first-dense[:,1];
  dense[:,3] := dense[:,1]-last-dense[:,2];
  dense[:,4] := zeros(size(x,1));
end hermiteStep;
