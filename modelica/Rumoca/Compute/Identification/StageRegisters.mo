// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
model StageRegisters "Estimate register use when the compiler can expand a loop nest"
  input Real extent = 1 "Positive trip count of the inner tile";
  input Real unroll = 1 "Requested expansion factor";
  input Real budget = 0 "Register ceiling per thread from an explicit launch bound, or zero";
  input Real measured = 0 "Registers per thread from a completed compile, zero for prediction";
  input Real history[2] = zeros(2) "Sum of charged fractions and sample count for this stage";
  output Real updated[2];
  output Real estimate "Predicted registers or zero to use the ordinary resource fit";
equation
  (updated,estimate) = fitRegisterFraction(extent,unroll,budget,measured,history);
end StageRegisters;
