within Rumoca.Rendering;
model CloudSegment "Sun and sky scattering along one volume segment, linear RGB"
  input Real height "Fractional height in the current layer";
  input Real height_km, range_km, length_km, visibility_km;
  input Real density, sunDepth, skyDepth "Local density and integrated cloud paths in km";
  input Real solarSine, phaseCosine, storm, moonlight, quality;
  output Real red, green, blue, opacity;
protected
  Real s, sun, daylight, day, dusk, phase, forward, backward, diffusePhase;
  Real extinction, tau, single, second, third, radiance, peak, direct, ambient, skyAccess, bounce;
  Real air, horizon, cutoff, moonless, lunar, night, hazeRed, hazeGreen, hazeBlue;
equation
  // Higher tops catch the last sunlight while the bases are in twilight.
  s=min(1,max(0,(solarSine+0.032+0.008*height_km)/0.12));
  sun=s*s*(3-2*s);
  daylight=min(1,max(0,(solarSine+0.13)/0.31));
  day=daylight*daylight*(3-2*daylight);
  dusk=exp(-6.7*abs(solarSine));
  phase=min(1,max(-1,phaseCosine));
  // Two Henyey-Greenstein lobes with the 4*pi normalization absorbed
  // into the light gain. Successive scattering orders lose directionality.
  forward=0.5644/(1.4356-1.32*phase)^1.5;
  backward=0.9424/(1.0576+0.48*phase)^1.5;
  diffusePhase=0.91/(1.09-0.6*phase)^1.5;
  extinction=8.4+3.3*storm;
  tau=extinction*(sunDepth+0.018*density);
  single=exp(-tau)*(0.33*forward+0.36*backward);
  second=exp(-0.34*tau)*(0.105+0.146*diffusePhase);
  third=0.091*exp(-0.14*tau)*min(1,max(0,quality));
  radiance=sun*(single+second+third)*(1-0.62*storm);
  peak=max(0,radiance-0.50);
  direct=min(0.5,radiance)+peak/(1+1.61*peak);
  // Cloud above the sample occludes the sky hemisphere. Ground bounce
  // supplies warm fill below, especially under a sunlit broken deck.
  skyAccess=exp(-4.1*skyDepth-0.26*density);
  bounce=(1-height)*(0.033+0.047*max(0,solarSine))*(1-0.75*storm);
  ambient=day*(1-0.70*storm)*(0.066+0.16*skyAccess+0.095*height);
  night=1-day;
  moonless=night*(0.0024+0.003*skyAccess);
  lunar=max(0,moonlight)*night*(1-0.64*storm)*(0.009+0.013*skyAccess+0.047*(single+second));
  // Fade toward the aerosol color over long slant paths. Keep the air
  // extinction separate from cloud optical depth, including in fog.
  air=exp(-1.35*range_km/max(0.3,visibility_km));
  horizon=min(1,max(0,(range_km-18)/20));
  cutoff=1-horizon*horizon*(3-2*horizon);
  opacity=1-exp(-extinction*density*length_km*air*air*cutoff);
  hazeRed=(1-air)*(day*(0.56+0.21*dusk)+0.004*night);
  hazeGreen=(1-air)*(day*(0.72-0.19*dusk)+0.006*night);
  hazeBlue=(1-air)*(day*(0.86-0.38*dusk)+0.012*night);
  red=hazeRed+air*(moonless+0.74*lunar+ambient*(0.80+0.16*dusk)
    +bounce*day+direct*(0.93+0.41*dusk));
  green=hazeGreen+air*(1.53*moonless+0.86*lunar+ambient*(0.91-0.17*dusk)
    +0.9*bounce*day+direct*(0.91-0.64*dusk));
  blue=hazeBlue+air*(2.95*moonless+lunar+ambient*(1.15-0.13*dusk)
    +0.72*bounce*day+direct*(0.93-0.94*dusk));
end CloudSegment;
