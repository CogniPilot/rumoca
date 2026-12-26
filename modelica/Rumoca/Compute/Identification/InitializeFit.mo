// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
model InitializeFit "Prepare one independent calibration"
  input Real penalty = 1;
  output Real projection[31,13];
  output Real covariance[32,32];
equation
  (projection,covariance) = initialize(penalty);
end InitializeFit;
