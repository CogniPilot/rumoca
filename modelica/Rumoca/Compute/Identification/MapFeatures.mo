// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model MapFeatures "Time for a contiguous independent map with a chain of dependent updates"
  input Real points = 1;
  input Real depth = 1;
  input Real cacheBytes = 1;
  input Real workers = 1;
  input Real device = 1;
  output Real analytic[32];
  output Real shape[12];
  output Real baseNs;
equation
  (analytic, shape, baseNs) = encodeMapFeatures(points, depth, cacheBytes, workers, device);
end MapFeatures;
