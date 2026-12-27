// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Compute.Identification;
function fitTileStorage "Recover a common byte stride across layouts with separate fixed costs"
  input Real samples[:,:] "Bytes per block by layout and tile count, starting at zero. Negative denotes unknown";
  output Real bytes[size(samples,1),size(samples,2)] "Measured or inferred bytes, negative if unknown";
protected
  Integer anchor[size(samples,1)];
  Real stride, delta, candidate;
  Boolean consistent;
algorithm
  bytes := samples;
  anchor := fill(0, size(samples,1));
  stride := -1;
  consistent := true;
  for i in 1:size(samples,1) loop
    for j in 1:size(samples,2) loop
      if samples[i,j] >= 0 then
        if anchor[i] == 0 then
          anchor[i] := j;
        else
          delta := samples[i,j]-samples[i,anchor[i]];
          if stride < 0 then
            stride := floor(delta/(j-anchor[i]));
          end if;
          consistent := consistent and stride >= 0 and
            abs(delta-stride*(j-anchor[i])) < 0.5;
        end if;
      end if;
    end for;
  end for;
  // Do not extrapolate if alignment, saturation or another live buffer
  // invalidates the fit. A layout without a fixed-cost sample stays unknown.
  if consistent and stride >= 0 then
    for i in 1:size(samples,1) loop
      if anchor[i] > 0 then
        for j in 1:size(samples,2) loop
          candidate := samples[i,anchor[i]]+stride*(j-anchor[i]);
          if candidate >= 0 then
            bytes[i,j] := candidate;
          end if;
        end for;
      end if;
    end for;
  end if;
end fitTileStorage;
