// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Identification;
function encodeStageTraffic "Sector count and savings against scalar stores of the same payload"
  input Real lanes;
  input Real packetBytes;
  input Real stride;
  input Real offset;
  input Real sectorBytes;
  input Real scalarBytes;
  output Real sectors[3];
  output Real savings "Fraction of requested sectors saved, or negative for an invalid layout";
protected
  Real base[3];
algorithm
  sectors := Rumoca.Compute.Execution.warpSectors(lanes,packetBytes,stride,offset,sectorBytes);
  base := Rumoca.Compute.Execution.warpSectors(lanes,scalarBytes,stride,offset,sectorBytes);
  if sectors[1]<0 or base[1]<0 or packetBytes<scalarBytes then
    savings := -1;
  elseif floor(packetBytes/scalarBytes)*scalarBytes<>packetBytes then
    savings := -1;
  elseif base[1]==0 then
    savings := 0;
  else
    savings := 1-(sectors[1]*scalarBytes)/(base[1]*packetBytes);
  end if;
end encodeStageTraffic;
