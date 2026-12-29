within Rumoca.Rendering;
model CondensationSample "Wing vortex or expanding condensation cone in vehicle coordinates"
  input Real axial, up, side, turbulence, strength, wake;
  input Real height_km, solarSine, forwardLobe, storm, lightSide, moonlight;
  output Real red, green, blue, extinction;
  CloudSegment illumination(height=min(1,max(0,(height_km-0.86)/1.57)),
    height_km=height_km,range_km=0,length_km=0.001,visibility_km=1,
    density=min(1,extinction),skyDepth=0,quality=1,
    sunDepth=0.20*(0.42-0.36*lightSide)*(1-0.62*wake),
    solarSine=solarSine,phaseCosine=max(0,forwardLobe)^(1.0/12),storm=storm,moonlight=moonlight);
protected
  Real radial, separation, cone, trail, spread, age, start, finish;
  Real sweep, cover, crest, span, sheet, coreUp, coreOut, ribbon, swirl;
equation
  radial=sqrt(up*up+side*side);
  separation=(radial-0.07-0.50*axial)/(0.10+0.04*turbulence);
  cone=exp(-separation*separation)*(0.33+0.67*turbulence);
  // Wake coordinates use positive side outboard on both wings. Condensate
  // forms progressively along the swept leading edge, then rolls off aft.
  sweep=min(1,max(0,(axial-0.09-0.32*side+0.04*(turbulence-0.5))/0.16));
  cover=sweep*sweep*(3-2*sweep);
  swirl=turbulence-0.5;
  crest=(up-0.033+0.082*axial-0.05*swirl)/(0.055+0.098*axial);
  span=(side-0.064-0.15*axial)/(0.21+0.073*axial);
  sheet=cover*exp(-crest*crest-span*span)*(0.33+0.67*turbulence);
  coreUp=(up-0.05-0.12*axial-0.064*swirl)/(0.036+0.073*axial);
  coreOut=(side+0.20-0.32*axial+0.043*swirl)/(0.036+0.04*axial);
  ribbon=exp(-coreUp*coreUp-coreOut*coreOut)*(0.52+0.48*turbulence);
  trail=0.72*sheet+0.66*ribbon;
  spread=min(1,max(0,(radial-0.36)/0.14));
  start=min(1,max(0,axial/(0.12+0.02*wake)));
  finish=min(1,max(0,(axial-0.56+0.23*wake)/(0.44+0.23*wake)));
  age=start*start*(3-2*start)*(1-finish*finish*(3-2*finish));
  extinction=strength*age*(1-spread*spread*(3-2*spread))*(cone+(trail-cone)*wake);
  red=illumination.red;
  green=illumination.green;
  blue=illumination.blue;
end CondensationSample;
