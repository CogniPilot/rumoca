// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function encodeStageDuration "Duration features conditioned on measured or predicted resources"
  input Real design[32] "From encodeStageDesign";
  input Real device[6] "Warp width, block slots, registers per thread, shared bytes, SM count, grid size";
  input Real allocation[4] "Registers, shared bytes, local bytes and resident blocks";
  input Real projection[31,13] "Fixed hidden layer from initialize";
  output Real duration[32] "Predict time relative to the same stage on the original schedule";
protected
  Real z;
algorithm
  duration := encodeStageService(design,device,allocation);
  for i in 1:7 loop
    z := projection[i,1];
    for j in 1:12 loop
      z := z+duration[j+1]*projection[i,j+1];
    end for;
    duration[i+18] := tanh(z);
  end for;
end encodeStageDuration;
