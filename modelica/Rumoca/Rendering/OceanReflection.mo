// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model OceanReflection "Reflection weights for a wind-roughened ocean surface"
  input Real speed "Wind driving short waves, in metres per second";
  input Real slope "Magnitude of the resolved water slope";
  input Real cosine "Cosine of the viewing angle to the surface normal";
  output Real fresnel "Fraction of water radiance from reflection";
  output Real sceneWeight "Fraction of the reflection carried by coherent scene detail";
protected
  Real windBlend, slopeBlend, chop, fade, grazing;
equation
  windBlend = min(1,max(0,(speed - 1.8)/7.2));
  slopeBlend = min(1,max(0,(slope - 0.10)/0.24));
  chop = max(windBlend^2*(3 - 2*windBlend),slopeBlend^2*(3 - 2*slopeBlend));
  fade = min(1,max(0,(chop - 0.90)/0.10));
  sceneWeight = (1 - 0.90*chop)*(1 - fade^2*(3 - 2*fade));
  grazing = 1 - min(1,max(0,cosine));
  fresnel = 0.02 + 0.98*grazing^5;
end OceanReflection;
