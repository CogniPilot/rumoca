// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model FitLink "Fit one direction using medians at two training sizes"
  input Real smallBytes = 8, largeBytes = 16777216;
  input Real smallNs = 1, largeNs = 2;
  output Real setupNs, bytesPerNs;
equation
  (setupNs,bytesPerNs) = fitTransferLink(smallBytes,largeBytes,smallNs,largeNs);
end FitLink;
