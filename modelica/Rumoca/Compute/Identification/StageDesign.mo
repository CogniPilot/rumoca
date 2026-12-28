// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model StageDesign "Allocation features for a candidate schedule"
  input Real plan[8] = {1,1,1,1,1,1,0,0};
  input Real device[6] = {32,1,1,1,1,1};
  input Real uniformControl = 0 "Warp votes on shared loop bounds and stopping decisions";
  input Real bands[2] = zeros(2) "Band count for this partition and for one row per worker, or zeros if unavailable";
  input Real fuseUpdateFold = 0 "One when each worker feeds its own updated entries into the ordered fold";
  input Real storeSavings = 0 "Producer sector savings from encodeStageTraffic, zero on the consumer";
  output Real design[32];
equation
  design = encodeStageDesign(plan,device,uniformControl,bands,fuseUpdateFold,storeSavings);
end StageDesign;
