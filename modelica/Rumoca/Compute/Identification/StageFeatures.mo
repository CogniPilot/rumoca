// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model StageFeatures "Features for prediction of a compiled stage on a known device"
  input Real plan[8] = {1,1,1,1,1,1,0,0};
  input Real device[6] = {32,1,1,1,1,1};
  input Real allocation[4] = ones(4);
  input Real projection[31,13] = zeros(31,13);
  input Real covariance[32,32] = identity(32);
  input Real uniformControl = 0 "Warp votes on shared loop bounds and stopping decisions";
  input Real bands[2] = zeros(2) "Band count for this partition and for one row per worker, or zeros if unavailable";
  input Real fuseUpdateFold = 0 "One when each worker feeds its own updated entries into the ordered fold";
  input Real storeSavings = 0 "Producer sector savings from encodeStageTraffic, zero on the consumer";
  output Real design[32];
  output Real duration[32];
  output Real leverage;
equation
  (design,duration,leverage) = encodeStageFeatures(plan,device,allocation,projection,covariance,uniformControl,bands,fuseUpdateFold,storeSavings);
end StageFeatures;
