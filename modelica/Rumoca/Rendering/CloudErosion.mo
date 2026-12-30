within Rumoca.Rendering;
model CloudErosion "Fine-scale density weights at the current sampling distance"
  input Real stride(unit="km"), quality;
  output Real billow, eddy, grain;
protected
  Real a, b, c;
equation
  a=min(1,max(0,(stride-0.03)/0.09));
  b=min(1,max(0,(stride-0.015)/0.068));
  c=min(1,max(0,(stride-0.01)/0.036));
  billow=0.145*(1-a*a*(3-2*a));
  eddy=0.102*(1-b*b*(3-2*b))*min(1,max(0,quality));
  grain=0.070*(1-c*c*(3-2*c))*min(1,max(0,quality-1));
end CloudErosion;
