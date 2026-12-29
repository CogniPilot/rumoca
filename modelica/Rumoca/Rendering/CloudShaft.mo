within Rumoca.Rendering;
model CloudShaft "Premultiplied in-scattered sunlight in the air beneath a cloud deck"
  input Real sunlit "Mean directional transmittance along the air column";
  input Real range_km, visibility_km, solarSine, phaseCosine, storm;
  output Real red, green, blue, opacity;
protected
  Real reach, cosine, phase, scatter, glow, day;
equation
  reach=min(14,max(0,range_km));
  cosine=max(0,min(1,phaseCosine));
  phase=0.42/(1.49-1.4*cosine)^1.5;
  day=min(1,max(0,solarSine/0.08));
  glow=exp(-7*abs(solarSine));
  opacity=day*(1-exp(-0.155*reach/max(1.5,visibility_km)));
  scatter=opacity*sunlit*(1-0.68*storm)*(0.51+0.39*phase);
  red=scatter*(1.01+0.11*glow);
  green=scatter*(0.97-0.63*glow);
  blue=scatter*(0.94-0.92*glow);
end CloudShaft;
