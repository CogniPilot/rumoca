// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
model StageDuration "Predictor inputs for a compiled stage"
  input Real design[32] = zeros(32);
  input Real device[6] = {32,1,1,1,1,1};
  input Real allocation[4] = ones(4);
  input Real projection[31,13] = zeros(31,13);
  output Real duration[32];
equation
  duration = encodeStageDuration(design,device,allocation,projection);
end StageDuration;
