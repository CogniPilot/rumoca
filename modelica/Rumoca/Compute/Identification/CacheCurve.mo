// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model CacheCurve "Evaluate a cache latency curve within a measured interval"
  input Real bytes=2048;
  input Real lowerBytes=1024, upperBytes=4096;
  input Real lowerNs=1, upperNs=2;
  output Real ns;
equation
  ns = interpolateCacheTime(bytes, lowerBytes, upperBytes, lowerNs, upperNs);
end CacheCurve;
