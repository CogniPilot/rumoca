// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model StageDesign "Allocation features for a candidate schedule"
  input Real plan[8] = {1,1,1,1,1,1,0,0};
  input Real device[6] = {32,1,1,1,1,1};
  output Real design[32];
equation
  design = encodeStageDesign(plan,device);
end StageDesign;
