// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model CacheFeatures "Nanoseconds per access for repeated walks of a private buffer"
  input Real bytes = 1;
  input Real l1Bytes = 1;
  input Real l2Bytes = 1;
  input Real l3Bytes = 1;
  input Real domainWorkers = 1;
  input Real totalWorkers = 1;
  input Real lineBytes = 1;
  output Real analytic[32];
  output Real shape[12];
  output Real baseNs;
equation
  (analytic, shape, baseNs) = encodeCacheFeatures(bytes, l1Bytes, l2Bytes, l3Bytes, domainWorkers, totalWorkers, lineBytes);
end CacheFeatures;
