within Rumoca.Rendering;
model ExhaustSample "Linear emission and density along the hot jet downstream of the exit"
  input Real axial, radial, turbulence, strength, observerAxial, observerRadial, sightRadius;
  output Real red, green, blue, extinction;
protected
  Real diamonds, width, fade, envelope, cooling, glow, tip;
  Real embedded, radius, exitCore, ignition;
equation
  diamonds=0.5+0.5*cos(axial*42+0.72*turbulence);
  width=(0.253+0.026*turbulence-0.039*diamonds)*(1-0.41*axial);
  fade=min(1,max(0,axial/0.99));
  envelope=1-fade*fade*(3-2*fade);
  // Inside the core, project the near field onto the exit aperture. This
  // keeps the surrounding airframe visible through the cooler outer gas.
  embedded=min(1,max(0,(0.42-observerRadial)/0.19))
    *min(1,max(0,(1.25-observerAxial)/0.65))
    *min(1,max(0,observerAxial/0.05));
  radius=max(radial,sightRadius*embedded*embedded*(3-2*embedded));
  tip=min(1,max(0,(axial-0.12)/0.69));
  cooling=tip*tip*(3-2*tip);
  exitCore=min(1,max(0,(0.232-radius)/0.089));
  ignition=min(1,max(0,strength/2.6));
  extinction=2.3*ignition^2*exitCore^2*(3-2*exitCore)*max(0,1-axial/0.21)
    +strength*exp(-3.35*radius*radius/(width*width))*envelope*
    (0.13+0.35*envelope*envelope)*(0.78+0.39*turbulence);
  glow=0.68+0.26*diamonds*diamonds+0.11*turbulence;
  red=(1.06-0.41*cooling)*glow;
  green=(0.55-0.38*cooling)*glow;
  blue=(0.30-0.21*cooling)*glow;
end ExhaustSample;
