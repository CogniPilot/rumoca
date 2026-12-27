// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model ExplorationRadius "Uncertainty of a stage duration estimate"
  input Real duration[32] = zeros(32);
  input Real covariance[32,32] = identity(32);
  output Real radius;
equation
  radius = banditRadius(duration,covariance);
end ExplorationRadius;
