// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model OceanSky "Shared clear sky and solar radiance for the Ocean viewports"
  input Real rayEast, rayNorth, rayUp "Unit viewing direction in ENU";
  input Real sunEast, sunNorth, sunUp "Unit sun direction in ENU";
  input Real moonlight "Fractional illumination from the Moon";
  input Real footprint "Angular width of the sample in radians";
  output Real red, green, blue "Display-space sky radiance before cloud transport";
protected
  Real dayPhase;
  Real day;
  Real duskPhase;
  Real dusk;
  Real height;
  Real solarCosine;
  Real solarDistance;
  Real solarEdge;
  Real diskPhase;
  Real solarVisible;
  Real solar;
  Real lunarVisible;
  Real lunarLogCosine;
  Real lunar;
  Real night;
  Real sunset;
  Real daylight;
equation
  dayPhase = min(1,max(0,(sunUp+0.12)/0.30));
  day = dayPhase^2*(3-2*dayPhase);
  duskPhase = min(1,max(0,(abs(sunUp)-0.03)/0.45));
  dusk = 1-duskPhase^2*(3-2*duskPhase);
  height = 1-exp(-3.6*max(0,rayUp)^0.83);
  solarCosine = max(1e-20,min(1,rayEast*sunEast+rayNorth*sunNorth+rayUp*sunUp));
  solarDistance = sqrt(max(0,2*(1-solarCosine)));
  solarEdge = max(0.00005,0.5*footprint);
  diskPhase = min(1,max(0,(0.00465+solarEdge-solarDistance)/(2*solarEdge)));
  solarVisible = noEvent(if sunUp>0 and rayUp>=0 then 1 else 0);
  solar = solarVisible*(0.30*exp(64*log(solarCosine))+0.60*exp(1600*log(solarCosine))
    +1.4*diskPhase^2*(3-2*diskPhase));
  lunarLogCosine = log(max(1e-20,min(1,-(rayEast*sunEast+rayNorth*sunNorth+rayUp*sunUp))));
  lunarVisible = noEvent(if sunUp<0 and rayUp>0 then 1 else 0);
  lunar = lunarVisible*moonlight*(0.12*exp(160*lunarLogCosine)+0.85*exp(48000*lunarLogCosine));
  night = (1-day)*(0.13+0.87*moonlight);
  sunset = day*dusk;
  daylight = day*(1-dusk);
  red = (1-height)*(0.115*night+0.74*daylight+sunset)
    +height*(0.031*night+0.23*daylight+0.55*sunset)+solar+0.67*lunar;
  green = (1-height)*(0.17*night+0.82*daylight+0.64*sunset)
    +height*(0.060*night+0.46*daylight+0.48*sunset)+0.88*solar+0.78*lunar;
  blue = (1-height)*(0.25*night+0.89*daylight+0.42*sunset)
    +height*(0.13*night+0.72*daylight+0.59*sunset)+0.74*solar+0.97*lunar;
end OceanSky;
