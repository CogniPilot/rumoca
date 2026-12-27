// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function encodeStageFeatures "Resource and duration bases for one cooperative stage"
  input Real plan[8] "Pivot band, unroll, residency, tile extent, buckets, width, product layout, cached groups";
  input Real device[6] "Warp width, block slots, registers per thread, shared bytes, SM count, grid size";
  input Real allocation[4] "Registers, shared bytes, local bytes and resident blocks";
  input Real projection[31,13] "Fixed hidden layer from initialize";
  input Real covariance[32,32] "Inverse regularized Gram matrix from the observations so far";
  input Real uniformControl = 0 "One for voted decisions, zero for direct branches";
  input Real bands[2] = zeros(2) "Band count for this partition and for one row per worker, or zeros if unavailable";
  input Real fuseUpdateFold = 0 "One when each worker feeds its own updated entries into the ordered fold";
  input Real storeSavings = 0 "Producer sector savings from encodeStageTraffic, zero on the consumer";
  output Real design[32] "Predict compiled allocations from the proposed schedule";
  output Real duration[32] "Predict time relative to the same stage on the original schedule";
  output Real leverage "Linear bandit exploration radius before scaling";
algorithm
  design := encodeStageDesign(plan,device,uniformControl,bands,fuseUpdateFold,storeSavings);
  duration := encodeStageDuration(design,device,allocation,projection);
  leverage := banditRadius(duration,covariance);
end encodeStageFeatures;
