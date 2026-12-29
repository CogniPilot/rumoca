within Rumoca.Rendering;
model CloudSpectrum "Band-limit cloud cells, billows and entrained eddies to the ray footprint"
  input Real stride(unit="km");
  output Real broad, medium, small, detail;
protected
  Real a, b, c, d;
equation
  a=min(1,max(0,(stride-0.52)/1.25));
  b=min(1,max(0,(stride-0.27)/0.62));
  c=min(1,max(0,(stride-0.10)/0.29));
  d=min(1,max(0,(stride-0.044)/0.134));
  broad=0.48*(1-a*a*(3-2*a));
  medium=0.30*(1-b*b*(3-2*b));
  small=0.22*(1-c*c*(3-2*c));
  detail=0.243*(1-d*d*(3-2*d));
end CloudSpectrum;
