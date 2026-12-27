// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
model FitStep "Advance a regularized predictor by one measured sample"
  constant Integer n = 32;
  input Real x[n] = zeros(n);
  input Real measuredNs = 1;
  input Real baseNs = 1;
  input Real prior[n] = zeros(n);
  input Real covariance[n,n] = identity(n);
  output Real fitted[n];
  output Real posterior[n,n];
  output Boolean accepted;
equation
  (fitted,posterior,accepted) = observe(x,measuredNs,baseNs,prior,covariance);
end FitStep;
