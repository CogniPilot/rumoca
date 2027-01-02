// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Compute.Execution;
function warpSectors "Sectors touched by one aligned vector instruction on consecutive lanes"
  input Real lanes "Active contiguous lanes starting at the supplied address";
  input Real bytes "Bytes transferred per active lane";
  input Real stride "Bytes between the starting addresses of consecutive lanes";
  input Real offset "Byte address of the first lane relative to a sector boundary";
  input Real sectorBytes "Smallest coalesced transaction on this device";
  output Real sectors[3] "Requested sectors, ideal sectors, excess sectors, or all negative if invalid";
protected
  Real requested, ideal;
algorithm
  // Each aligned vector lies in a single sector. Smaller strides cannot
  // skip a sector. Larger strides cannot touch the same sector twice.
  if lanes<0 or lanes<>floor(lanes) or bytes<1 or bytes<>floor(bytes)
     or sectorBytes<bytes or stride<bytes or offset<0 then
    sectors := fill(-1.0,3);
  elseif floor(sectorBytes/bytes)*bytes<>sectorBytes or
         floor(stride/bytes)*bytes<>stride or floor(offset/bytes)*bytes<>offset then
    sectors := fill(-1.0,3);
  else
    requested := if lanes==0 then 0 else if stride>=sectorBytes then lanes
      else 1+floor((offset+(lanes-1)*stride)/sectorBytes)-floor(offset/sectorBytes);
    ideal := ceil(lanes*bytes/sectorBytes);
    sectors := {requested,ideal,requested-ideal};
  end if;
  annotation(Documentation(info="<html>
<p>For consecutive active lanes, the result lists requested, ideal and excess transaction
counts. With 32 lanes reading 4 bytes each at stride 4 from offset 0, a 32-byte sector gives
<code>{4,4,0}</code>. An offset of 4 gives <code>{5,4,1}</code>. Invalid alignment gives three
negative values.</p>
</html>"));
end warpSectors;
