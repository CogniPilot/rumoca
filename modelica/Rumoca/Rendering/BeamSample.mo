within Rumoca.Rendering;
model BeamSample "Illuminance on a diffuse surface from a deployed beam, in linear color"
  input Real range_m, reach_m, incidence, axisCos, coneCos, innerCos, sunUp, red, green, blue;
  output Real lampRed, lampGreen, lampBlue;
protected
  Real visible,penumbra,extent,transmission,day,exposure;
equation
  day=min(1,max(0,sunUp/.3));
  visible=1-.985*day*day*(3-2*day);
  penumbra=min(1,max(0,(axisCos-coneCos)/max(.000001,innerCos-coneCos)));
  extent=min(1,max(0,(1-range_m/max(.001,reach_m))/.35));
  transmission=visible*max(0,incidence)*penumbra*penumbra*(3-2*penumbra)
    *extent*extent*(3-2*extent)/(3.14159265*max(.04,range_m*range_m));
  // Map the peak channel to a soft shoulder before multiplying by the
  // albedo. A shared exposure preserves lamp chromaticity on near surfaces.
  exposure=transmission/(6.5+1.05*transmission*max(red,max(green,blue)));
  lampRed=red*exposure;
  lampGreen=green*exposure;
  lampBlue=blue*exposure;
end BeamSample;
