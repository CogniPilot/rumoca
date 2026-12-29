within Rumoca.Rendering;
model CloudProbe "Growing quadrature cells for secondary rays through a cloud"
  input Real index, quality "Zero-based sample and quality tier";
  output Real distance_km, width_km, stride_km, count;
protected
  Real tier, scale, growth;
equation
  tier=min(2,max(0,quality));
  count=2+0.5*(EarthAtmosphere.CloudBudget.directCapacity-2)*tier;
  scale=0.21-0.078*tier;
  growth=(2.25-0.18*tier)^index;
  width_km=scale*growth;
  distance_km=scale*(growth-1)/(1.25-0.18*tier)+0.5*width_km;
  stride_km=0.024+width_km*0.31;
end CloudProbe;
