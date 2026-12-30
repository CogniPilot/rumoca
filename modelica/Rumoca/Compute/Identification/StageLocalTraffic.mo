// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model StageLocalTraffic "Compiled local memory features for a matched deployment"
  input Real work[7] = ones(7);
  input Real origin[7] = ones(7);
  output Real correction[32];
  output Boolean valid;
equation
  (correction,valid) = encodeStageLocalTraffic(work,origin);
end StageLocalTraffic;
