within Rumoca.Rendering;
model LampPixel "Unresolved lamp and optical scatter, normalized by footprint radius"
  input Real r2, radiance;
  output Real glow;
equation
  glow = radiance*(2.2*exp(-r2*28)+0.23*exp(-r2*6))*max(0,1-r2);

end LampPixel;
