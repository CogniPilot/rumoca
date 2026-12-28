// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
function fitRegisterFraction "Estimate register use when the compiler can expand a loop nest"
  input Real extent "Positive trip count of the inner tile";
  input Real unroll "Requested expansion factor";
  input Real budget "Register ceiling per thread from an explicit launch bound, or zero";
  input Real measured "Registers per thread from a completed compile, zero for prediction";
  input Real history[2] "Sum of charged fractions and sample count for this stage";
  output Real updated[2];
  output Real estimate "Predicted registers or zero to use the ordinary resource fit";
protected
  Boolean exposed;
  Boolean observe;
algorithm
  // Once the inner loop is completely expanded the outer loop can be
  // unrolled as well. Calibrate that regime against its requested ceiling.
  exposed := budget > 0 and unroll >= extent;
  observe := exposed and measured > 0;
  updated[1] := history[1] + (if observe then measured/max(1,budget) else 0);
  updated[2] := history[2] + (if observe then 1 else 0);
  estimate := if exposed and history[2] > 0 then budget*history[1]/max(1,history[2]) else 0;
end fitRegisterFraction;
