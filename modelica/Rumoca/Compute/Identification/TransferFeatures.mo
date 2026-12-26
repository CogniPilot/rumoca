// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model TransferFeatures "Duration of one synchronized transfer with a fixed direction and host allocation policy"
  input Real bytes = 1;
  input Real setupNs = 1;
  input Real bytesPerNs = 1;
  input Real cacheBytes = 1;
  output Real analytic[32];
  output Real shape[12];
  output Real baseNs;
equation
  (analytic, shape, baseNs) = encodeTransferFeatures(bytes, setupNs, bytesPerNs, cacheBytes);
end TransferFeatures;
