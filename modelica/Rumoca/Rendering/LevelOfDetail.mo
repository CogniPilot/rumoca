// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model LevelOfDetail "Complementary coverage for a pair of ECS mesh levels in one view"
  input Real pixels "Projected diameter in viewport pixels";
  input Real center "Transition diameter in pixels";
  input Real band(min=1) "Transition width in pixels";
  input Real pixelX, pixelY "Pixel coordinates measured from the lower left";
  output Real nearWeight "Near mesh coverage. The far mesh gets the remaining pixels";
  output Real threshold "Both meshes must use the same threshold in each pixel";
protected
  Real t, location, cell;
equation
  t=min(1.0,max(0.0,0.5+(pixels-center)/max(1.0,band)));
  nearWeight=t*t*(3.0-2.0*t);
  location=noEvent(floor(pixelX)*0.06711056+floor(pixelY)*0.00583715);
  cell=noEvent(52.9829189*(location-floor(location)));
  threshold=noEvent(cell-floor(cell));
end LevelOfDetail;
