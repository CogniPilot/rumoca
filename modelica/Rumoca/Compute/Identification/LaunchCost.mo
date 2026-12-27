// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
model LaunchCost "Conservative service time for a legal GPU launch"
  input Real ratio = 1;
  input Real logError = 0;
  input Real radius = 0;
  input Real reference[3] = zeros(3);
  input Real observed[3] = zeros(3);
  output Real cost;
  output Real worstWindow;
equation
  (cost,worstWindow) = guardLaunchCost(ratio,logError,radius,reference,observed);
end LaunchCost;
