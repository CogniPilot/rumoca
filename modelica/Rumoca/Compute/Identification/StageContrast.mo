// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
model StageContrast "Features relative to a timed schedule of the same kernel"
  input Real design[32] = zeros(32);
  input Real origin[32] = zeros(32);
  input Real device[6] = {32,1,1,1,1,1};
  input Real allocation[4] = ones(4);
  input Real reference[4] = ones(4);
  output Real resources[32];
  output Real duration[32];
equation
  (resources,duration) = encodeStageContrast(design,origin,device,allocation,reference);
end StageContrast;
