// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.


within Rumoca.Compute.Identification;
model LaunchCurve "Hardware execution-time priors with kernel-specific calibration"
  input Real lower[5] = ones(5);
  input Real upper[5] = ones(5);
  input Real query[4] = ones(4);
  output Real prediction[3];
equation
  prediction = encodeLaunchCurve(lower,upper,query);
end LaunchCurve;
