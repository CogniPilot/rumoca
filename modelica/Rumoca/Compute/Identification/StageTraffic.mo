// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
model StageTraffic "Aligned packets issuing one strided store per lane"
  input Real lanes = 32;
  input Real packetBytes = 16;
  input Real stride = 64 "Distance in bytes between successive row starts";
  input Real offset = 0 "Byte address of lane zero within a sector";
  input Real sectorBytes = 32;
  input Real scalarBytes = 4 "Width of one coefficient";
  output Real sectors[3] "Requested, ideal and excess sectors per warp instruction";
  output Real savings "Fraction of requested sectors saved against scalar access";
equation
  (sectors,savings) = encodeStageTraffic(lanes,packetBytes,stride,offset,sectorBytes,scalarBytes);
end StageTraffic;
