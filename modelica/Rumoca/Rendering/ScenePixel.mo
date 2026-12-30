// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model ScenePixel "Composite a lit material and its emission through a column of air and water"
  input Real litRed, litGreen, litBlue;
  input Real glowRed, glowGreen, glowBlue;
  input Real waterPath, fill, haze;
  output Real red, green, blue;
protected
  Real clear;
equation
  clear=1-min(1,max(0,haze));
  red=clear*(litRed+glowRed*exp(-0.19*waterPath))+haze*0.36*fill;
  green=clear*(litGreen+glowGreen*exp(-0.090*waterPath))+haze*0.55*fill;
  blue=clear*(litBlue+glowBlue*exp(-0.057*waterPath))+haze*0.72*fill;
end ScenePixel;
