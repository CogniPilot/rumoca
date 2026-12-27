// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function encodeStageFeatures "Resource and duration bases for one cooperative stage"
  input Real plan[8] "Pivot band, unroll, residency, tile extent, buckets, width, product layout, cached groups";
  input Real device[6] "Warp width, block slots, registers per thread, shared bytes, SM count, grid size";
  input Real allocation[4] "Registers, shared bytes, local bytes and resident blocks";
  input Real projection[31,13] "Fixed hidden layer from initialize";
  input Real covariance[32,32] "Inverse regularized Gram matrix from the observations so far";
  output Real design[32] "Predict compiled allocations from the proposed schedule";
  output Real duration[32] "Predict time relative to the same stage on the original schedule";
  output Real leverage "Linear bandit exploration radius before scaling";
protected
  Real band, unroll, tile, bound, bins, span, saturation, wave, z;
  Real shape[12];
algorithm
  band := plan[1]/device[1];
  unroll := plan[2]/plan[1];
  bound := plan[3]/device[2];
  tile := plan[4]/(1+plan[4]);
  bins := log(1+plan[5])/log(1+device[1]);
  span := log(1+plan[6])/log(1+device[1]);
  design := zeros(32);
  design[1] := 1;
  design[2] := band;
  design[3] := unroll;
  design[4] := tile;
  design[5] := bound;
  design[6] := bins;
  design[7] := span;
  design[8] := if plan[5]>0 then 1 else 0;
  design[9] := if plan[3]>0 then 1 else 0;
  design[10] := if plan[4]>0 then 1 else 0;
  design[11] := log(plan[1])/log(device[1]);
  design[12] := log(plan[2])/log(device[1]);
  design[13] := band*unroll;
  design[14] := tile*tile;
  design[15] := unroll*bound;
  design[16] := band*bound;
  design[17] := band*tile;
  design[18] := design[12]*bound;
  design[19] := design[11]*design[12];
  design[20] := bins*span;
  design[21] := bins*bins;
  design[22] := span*span;
  design[23] := tile*bound;
  design[24] := band*band;
  design[25] := bound*bound;
  design[26] := unroll*unroll;
  // The first cached contact group enables the register backup of the
  // leading triangle only when the product already uses resident rows.
  design[27] := if plan[8]>0 then 1 else 0;
  design[28] := plan[8]/device[1];
  design[29] := if plan[8]>0 and plan[7]>1 then 1 else 0;
  design[30] := if plan[3]>0 then 1/plan[3] else 0;
  // Distinguish sparse reads and caching. Layout indices have no metric.
  design[31] := if plan[7]>0 then 1 else 0;
  design[32] := if plan[7]>1 then 1 else 0;

  // Only the prediction path uses estimated allocations. Calibration uses
  // the realized allocation and residency returned by the driver.
  saturation := device[6]/max(1,device[5]*allocation[4]);
  wave := max(1,ceil(saturation));
  shape := {band,unroll,bound,tile,bins,span,allocation[1]/device[3],
    allocation[2]/device[4],log(1+allocation[3])/log(1+device[3]),
    allocation[4]/device[2],saturation/wave,log(wave)/log(1+device[2])};
  duration := zeros(32);
  duration[1] := 1;
  for j in 1:12 loop
    duration[j+1] := shape[j];
  end for;
  for j in 8:12 loop
    duration[j+6] := design[j];
  end for;
  duration[28:30] := design[27:29];
  duration[31:32] := design[31:32];
  for i in 1:9 loop
    z := projection[i,1];
    for j in 1:12 loop
      z := z+shape[j]*projection[i,j+1];
    end for;
    duration[i+18] := tanh(z);
  end for;
  // Li et al. (2010), LinUCB. The search minimizes elapsed time and
  // therefore subtracts the scaled radius from the predicted log cost.
  leverage := sqrt(max(0,duration*(covariance*duration)));
end encodeStageFeatures;
