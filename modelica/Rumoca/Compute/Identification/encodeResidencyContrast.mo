// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
function encodeResidencyContrast "Change in the service of a fixed grid under a residency ceiling"
  input Real layout[6] "Blocks, warps per block, SMs, schedulers per SM, original and proposed blocks per SM";
  input Real share "Fraction of the original graph spent in this stage";
  output Real contrast[32] "Basis for the log ratio of complete graph times";
protected
  Real demand;
  Real warps;
  Real partitions;
  Real active;
  Real waves;
  Real tail;
  Real issue;
  Real perScheduler;
  Real response[2,8];
  Real delta;
algorithm
  // Keep the final partial wave on the critical SM. Once the grid fits in
  // one wave a larger reservation limit has no effect on concurrent work.
  demand := ceil(layout[1]/layout[3]);
  warps := layout[2];
  partitions := layout[4];
  for k in 1:2 loop
    active := min(demand,layout[4+k]);
    waves := ceil(demand/active);
    tail := demand-(waves-1)*active;
    perScheduler := active*warps/partitions;
    issue := (waves-1)*ceil(perScheduler)+ceil(tail*warps/partitions);
    response[k,1] := log(waves);
    response[k,2] := log(issue);
    response[k,3] := log(perScheduler);
    response[k,4] := perScheduler;
    response[k,5] := 1/perScheduler;
    response[k,6] := min(1,perScheduler);
    response[k,7] := demand/(active*waves);
    response[k,8] := perScheduler/ceil(perScheduler);
  end for;
  // Center at the issued binary. A no-op produces an exact zero contrast
  // for every set of fitted coefficients, even on a single-block grid.
  for j in 1:8 loop
    delta := response[2,j]-response[1,j];
    contrast[j] := delta;
    contrast[j+8] := share*delta;
    contrast[j+16] := delta*abs(delta);
    contrast[j+24] := share*contrast[j+16];
  end for;
end encodeResidencyContrast;
