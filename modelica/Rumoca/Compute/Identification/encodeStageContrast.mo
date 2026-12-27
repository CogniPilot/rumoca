// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
function encodeStageContrast "Relative compiler allocation and service time from an observed deployment"
  input Real design[32] "Proposed schedule from encodeStageDesign";
  input Real origin[32] "Schedule used for the reference timing";
  input Real device[6] "Warp width, block slots, registers per thread, shared bytes, SM count, grid size";
  input Real allocation[4] "Registers, shared bytes, local bytes and resident blocks";
  input Real reference[4] "Corresponding measured allocation on the reference schedule";
  output Real resources[32] "Regress log ratios of charged resources";
  output Real duration[32] "Regress the log service time ratio";
protected
  Real edits;
  Real turns;
algorithm
  resources := design-origin;
  duration := encodeStageService(design,device,allocation)
             -encodeStageService(origin,device,reference);
  // Changes to a pivot band and unroll use their independent logarithms.
  // Count layout bits separately because the second bit enables caching.
  edits := 0;
  for j in 1:32 loop
    if (j>=4 and j<=7) or j==11 or j==12 or j==28 or j>=30 then
      if resources[j]<>0 then
        edits := edits+1;
      end if;
    end if;
  end for;
  // Allow the fit to learn a common response to changes along axes
  // without observations on both sides of the measured schedule.
  duration[1] := sqrt(edits);
  duration[19] := abs(resources[4]);
  duration[20] := abs(resources[5]);
  duration[21] := abs(resources[11])+abs(resources[12]);
  duration[22] := abs(resources[6])+abs(resources[7]);
  duration[23] := abs(resources[28]);
  turns := duration[13]*log(1+device[2]);
  // Retain the log wave ratio once, in natural units. Its scaled copy
  // gives way to the change in update and fold placement.
  duration[13] := resources[1];
  duration[24] := turns;
  duration[25] := abs(turns);
end encodeStageContrast;
