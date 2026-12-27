// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
model ResidencyContrast "Control one stage's occupancy while keeping the arithmetic and the other stages fixed"
  input Real layout[6](each min=1) = ones(6);
  input Real share(min=0,max=1) = 1;
  output Real contrast[32];
equation
  contrast = encodeResidencyContrast(layout, share);
end ResidencyContrast;
