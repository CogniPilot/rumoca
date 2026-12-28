// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
model StageAttribution "Use stage markers for attribution and the intact graph for elapsed time"
  input Real graph = 1;
  input Real ratios[2] = ones(2);
  input Real changed[2] = ones(2);
  input Real share = 0.5;
  output Real targets[2];
equation
  targets = attributeGraphTime(graph,ratios,changed,share);
end StageAttribution;
