// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model RoofTiers "Sample support for stepped roofs on broad non-residential footprints"
  input Real area "Footprint area in square metres, excluding courts";
  input Real cells,returns "Covered cells and usable above-ground returns";
  output Real candidate,covered,minHeight,maxHeight,binWidth,cellWidth;
  output Real minPatch,maxLevels;
  model Level "Reject weak peaks, mixed returns and nearby mechanical units"
    input Real samples,nearby,core,separation;
    output Real accepted;
  equation
    accepted = noEvent(if nearby >= max(64,0.018*samples) and
      core >= 0.70*nearby and separation >= 3.0 then 1 else 0);
  end Level;
  model Mask "Neighbourhood vote for membership in a nested upper storey"
    input Real low,high,above,count;
    output Real cutoff,occupied;
  equation
    cutoff = (low + high)*0.5;
    occupied = noEvent(if count >= 4 and above > 0.5*count then 1 else 0);
  end Mask;
equation
  candidate = noEvent(if area >= 720 then 1 else 0);
  covered = noEvent(if cells > 0 and returns >= 0.68*cells then 1 else 0);
  minHeight = 2.8;
  maxHeight = 200;
  binWidth = 0.5;
  cellWidth = 2;
  minPatch = max(48,0.003*area);
  maxLevels = 10;
end RoofTiers;
