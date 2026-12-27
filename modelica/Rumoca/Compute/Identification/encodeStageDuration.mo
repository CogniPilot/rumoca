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
  Real saturation, wave, z;
  Real shape[12];
algorithm
  // Only the prediction path uses estimated allocations. Calibration uses
  // the realized allocation and residency returned by the driver.
  saturation := device[6]/max(1,device[5]*allocation[4]);
  wave := max(1,ceil(saturation));
  shape := {design[2],design[3],design[5],design[4],design[6],design[7],
    allocation[1]/device[3],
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
  duration[26] := design[25];
  duration[27] := design[30];
  for i in 1:7 loop
    z := projection[i,1];
    for j in 1:12 loop
      z := z+shape[j]*projection[i,j+1];
    end for;
    duration[i+18] := tanh(z);
  end for;
end encodeStageDuration;
