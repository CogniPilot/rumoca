// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.


within Rumoca.Compute.Identification;
model LaunchContrast "Change in execution time for a repartitioned linear map"
  input Real shape[12] = ones(12);
  input Real widths[2] = ones(2);
  input Real residency[2] = ones(2);
  output Real contrast[32];
  output Real issueRatio;
equation
  (contrast,issueRatio) = encodeLaunchContrast(shape,widths,residency);
end LaunchContrast;
