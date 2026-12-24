// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model StraightEdgeCoverage "Box-filtered coverage of a straight edge and its displacement derivative"
  input Real normalX, normalY "Unit image-plane normal pointing from the low side to the high side";
  input Real width(min=1e-9)=1 "Pixel footprint width";
  input Real height(min=1e-9)=1 "Pixel footprint height";
  input Real offset "Signed displacement along the normal from the pixel centre to the boundary";
  output Real coverage "Fraction of the pixel on the low side";
  output Real density "Change in coverage per unit of normal edge displacement";
protected
  Real majorHalf, minorHalf, plateauLimit, supportLimit, distanceToLimit, tailCoverage;
equation
  majorHalf = max(abs(normalX)*width,abs(normalY)*height)/2;
  minorHalf = min(abs(normalX)*width,abs(normalY)*height)/2;
  plateauLimit = majorHalf - minorHalf;
  supportLimit = majorHalf + minorHalf;
  distanceToLimit = max(0,supportLimit-abs(offset));
  tailCoverage = distanceToLimit^2/max(1e-30,8*majorHalf*minorHalf);
  coverage = noEvent(if abs(offset) <= plateauLimit then 0.5+offset/(2*majorHalf)
    else (if offset < 0 then tailCoverage else 1-tailCoverage));
  density = noEvent(if abs(offset) >= supportLimit then 0
    else (if abs(offset) <= plateauLimit then 1/(2*majorHalf)
      else distanceToLimit/(4*majorHalf*minorHalf)));
end StraightEdgeCoverage;
