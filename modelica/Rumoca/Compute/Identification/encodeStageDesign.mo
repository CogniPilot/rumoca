// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function encodeStageDesign "Features for predicting compiler resource allocation"
  input Real plan[8] "Pivot band, unroll, residency, tile extent, buckets, width, product layout, cached groups";
  input Real device[6] "Warp width, block slots, registers per thread, shared bytes, SM count, grid size";
  input Real uniformControl = 0 "One for voted decisions, zero for direct branches";
  input Real bands[2] = zeros(2) "Band count for this partition and for one row per worker, or zeros if unavailable";
  input Real fuseUpdateFold = 0 "One when each worker feeds its own updated entries into the ordered fold";
  input Real storeSavings = 0 "Producer sector savings from encodeStageTraffic, zero on the consumer";
  output Real design[32] "Predict compiled allocations from the proposed schedule";
protected
  Real band, unroll, tile, bound, bins, span;
algorithm
  band := plan[1]/device[1];
  unroll := plan[2]/plan[1];
  bound := plan[3]/device[2];
  // Use the number of visits in the selected partition. The unpartitioned
  // path has zero visits and its own indicator. For queues and older traces
  // without a structural extent, keep the bounded knob feature.
  tile := if bands[2]>0 then bands[1]/max(1,bands[2]) else plan[4]/(1+plan[4]);
  bins := log(1+plan[5])/log(1+device[1]);
  span := log(1+plan[6])/log(1+device[1]);
  design := zeros(32);
  // Stages are fit separately. The producer may combine adjacent
  // stores, while only the consumer may fold on the update traversal.
  design[1] := storeSavings+fuseUpdateFold;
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
  // A vote changes the live ranges visible to the compiler. Its register
  // and spill response can differ with an explicit launch bound.
  design[25] := uniformControl*(1-design[9]);
  design[26] := unroll*unroll;
  // The first cached contact group enables the register backup of the
  // leading triangle only when the product already uses resident rows.
  design[27] := if plan[8]>0 then 1 else 0;
  design[28] := plan[8]/device[1];
  design[29] := if plan[8]>0 and plan[7]>1 then 1 else 0;
  design[30] := uniformControl;
  // Distinguish sparse reads and caching. Layout indices have no metric.
  design[31] := if plan[7]>0 then 1 else 0;
  design[32] := if plan[7]>1 then 1 else 0;
end encodeStageDesign;
