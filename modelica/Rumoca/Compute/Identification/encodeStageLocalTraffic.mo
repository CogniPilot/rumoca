// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function encodeStageLocalTraffic "Change in local memory intensity after accounting for instruction count"
  input Real work[7] "Slots, local loads and stores, local loads, their bytes, spill bytes, spill load bytes, local loads in loops";
  input Real origin[7] "Matched anchor using the same counting policy";
  output Real correction[32] "Basis for the existing log duration fit";
  output Boolean valid "Abort the fit on a new pressure regime";
protected
  Real invScale;
algorithm
  valid := work[1]>0 and origin[1]>0;
  for j in 2:7 loop
    valid := valid and work[j]>=0 and origin[j]>=0;
  end for;
  invScale := if valid then origin[1]/work[1] else 0;
  correction := zeros(32);
  for j in 2:7 loop
    correction[j-1] := if valid then (work[j]*invScale - origin[j])/(1+origin[j]) else 0;
    // Bound the normalized change by the cost of removing an entire class.
    // A jump from no spills to hundreds of spill bytes needs a new anchor.
    valid := valid and abs(correction[j-1])<=1;
  end for;
  correction := if valid then correction else zeros(32);
end encodeStageLocalTraffic;
