// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.


within Rumoca.Compute.Identification;
function encodeLaunchContrast "Relative service demand of two legal partitions of the same work"
  input Real shape[14] "Logical lanes at capacity, warp size, SMs, warp slots, schedulers, block limit, registers and shared bytes per SM, registers and local bytes per thread, static shared bytes per block, reference ns, fixed block size (zero for linear work), instances";
  input Real widths[2] "Reference and proposed threads per block or worker groups per instance";
  input Real residency[2] "Resident blocks per SM from the loaded image for each width";
  output Real contrast[32] "Centered basis for fitting the log time ratio";
  output Real issueRatio "Critical SM issue rounds relative to reference";
protected
  Real blockWidth, workers, passes;
  Real demand, capacity, warps, active, waves, last, issued, occupancy, sizeLog;
  Real regPressure, storagePressure, duration, delta;
  Real response[2,8];
algorithm
  // Full waves can overlap different numbers of blocks at different widths.
  // A final partial wave pays only for the work on its busiest SM. For a
  // sub-warp map, padded lanes return without executing the body.
  for k in 1:2 loop
    // A cyclic loop shares an instance's work between groups of lanes.
    // This is the service envelope at capacity. Fit the live fraction
    // using observations from that same workload and reduction policy.
    blockWidth := if shape[13] > 0 then shape[13] else widths[k];
    workers := if shape[13] > 0 then shape[14]*widths[k]*shape[2] else shape[1];
    passes := ceil(shape[1]/workers);
    demand := ceil(ceil(workers/blockWidth)/shape[3]);
    capacity := min(shape[6],residency[k]);
    warps := ceil(min(blockWidth,workers)/shape[2]);
    active := min(demand,capacity);
    waves := ceil(demand/active);
    last := demand-(waves-1)*active;
    issued := (waves-1)*ceil(active*warps/shape[5])+ceil(last*warps/shape[5]);
    occupancy := active*warps/shape[4];
    sizeLog := if shape[13] > 0 then log(widths[k]) else log(widths[k]/shape[2]);
    response[k,1] := log(issued*passes);
    response[k,2] := log(waves);
    response[k,3] := log(occupancy);
    response[k,4] := 1/(1+active*warps/shape[5]);
    response[k,5] := (active-last)/(waves*active);
    response[k,6] := sizeLog;
    response[k,7] := sizeLog*sizeLog;
    response[k,8] := (ceil(warps/shape[5])*shape[5]-warps)/shape[5];
  end for;
  issueRatio := exp(response[2,1]-response[1,1]);
  regPressure := shape[9]*shape[2]*shape[4]/shape[7];
  storagePressure := log(1+shape[10]/shape[2]+shape[11]*shape[6]/shape[8]);
  duration := log(1+shape[12]/exp(response[1,1]));
  for i in 1:8 loop
    delta := response[2,i]-response[1,i];
    contrast[i] := delta;
    contrast[8+i] := delta*regPressure;
    contrast[16+i] := delta*storagePressure;
    contrast[24+i] := delta*duration;
  end for;
end encodeLaunchContrast;
