// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function transferStageFootprint "Relative service prior for two compiled versions of one stage"
  input Real work[8] "Instruction slots and subsets for FP32, integer, shared, local, global, control and special functions";
  input Real origin[8] "Same categories and counting policy for the measured stage";
  input Real layout[6] "Blocks, threads per block, launches per observation, resident blocks per SM, registers and shared bytes";
  input Real reference[6] "Measured stage layout";
  input Real measuredNs "Measured time of the reference stage including any fixed overhead";
  input Real fixedNs "Independently measured fixed component, zero for kernel time alone";
  input Boolean comparable "Caller verified device, code generator, stage, precision, problem, loop exposure and counting policy";
  output Real priorNs "Baseline for observe and predict, negative if the transfer is unsupported";
  output Real residual[32] "Deltas in instruction mix and occupancy for the existing log residual fit";
  output Boolean probe "Measure on device before promoting a predicted win";
protected
  Boolean valid;
algorithm
  // Use region counts times expected visits when sampling a loop nest.
  // A raw image-size ratio requires similar paths and iteration counts.
  valid := comparable and measuredNs>fixedNs and fixedNs>=0 and work[1]>0 and origin[1]>0;
  for k in 1:4 loop
    valid := valid and layout[k]>0 and reference[k]>0;
    if k<=3 then
      valid := valid and layout[k]==reference[k];
    end if;
  end for;
  valid := valid and layout[5]>=0 and layout[6]>=0 and reference[5]>=0 and reference[6]>=0;
  for k in 2:8 loop
    valid := valid and work[k]>=0 and work[k]<=work[1] and origin[k]>=0 and origin[k]<=origin[1];
  end for;
  priorNs := if valid then fixedNs+(measuredNs-fixedNs)*(work[1]/origin[1]) else -1;
  residual := zeros(32);
  // Do not fit the same total-work ratio twice. Each class is a share
  // of its own program. A zero count is a genuine absence of that class.
  for k in 2:8 loop
    residual[k-1] := if valid then work[k]/work[1]-origin[k]/origin[1] else 0;
  end for;
  residual[8] := if valid then log(layout[4]/reference[4]) else 0;
  probe := not valid or layout[4]<>reference[4] or layout[5]<>reference[5] or layout[6]<>reference[6]
    or work[5]<>origin[5] or work[6]<>origin[6] or work[8]<>origin[8];
end transferStageFootprint;
