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
  annotation(Documentation(info="<html>
<p>Supply 32 feature values, 32 prior coefficients and their 32 by 32 covariance. One call
processes one timing sample. Check the acceptance flag before counting the sample in a
calibration.</p>
</html>"));
end FitStep;
