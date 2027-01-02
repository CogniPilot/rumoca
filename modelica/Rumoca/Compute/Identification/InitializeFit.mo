// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
model InitializeFit "Prepare one independent calibration"
  input Real penalty = 1;
  output Real projection[31,13];
  output Real covariance[32,32];
equation
  (projection,covariance) = initialize(penalty);
  annotation(Documentation(info="<html>
<p>The default penalty of 1 gives an identity covariance. Keep the projection fixed across
samples in a single calibration and pass the covariance to the first
<a href=\"modelica://Rumoca.Compute.Identification.FitStep\">FitStep</a>.</p>
</html>"));
end InitializeFit;
