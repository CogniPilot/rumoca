// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model Surface "One rasterized surface sample with linear color and directional lighting"
  input Real red;
  input Real green;
  input Real blue;
  input Real normalUp "Dot product of the unit surface normal and world up";
  input Real facing "Dot product of the unit surface normal and the light direction";
  input Real emission "Additional self-illumination as a fraction of the surface color";
  output Real outRed;
  output Real outGreen;
  output Real outBlue;
protected
  Real illumination;
equation
  illumination = 0.48 + 0.18*normalUp + 0.64*max(0, facing) + emission;
  outRed = min(1, max(0, red*illumination))^(1/2.2);
  outGreen = min(1, max(0, green*illumination))^(1/2.2);
  outBlue = min(1, max(0, blue*illumination))^(1/2.2);
end Surface;
