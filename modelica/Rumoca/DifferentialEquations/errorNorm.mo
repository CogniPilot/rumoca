// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
function errorNorm "Maximum componentwise weighted error"
  input Real error[:];
  input Real start[size(error,1)];
  input Real candidate[size(error,1)];
  input Real atol[size(error,1)];
  input Real rtol;
  output Real norm;
protected
  Real scaled;
algorithm
  norm := 0;
  for i in 1:size(error,1) loop
    scaled := abs(error[i])/(atol[i] + rtol*max(abs(start[i]),abs(candidate[i])));
    norm := if scaled >= 0 then max(norm,scaled) else 1e300;
  end for;
end errorNorm;
