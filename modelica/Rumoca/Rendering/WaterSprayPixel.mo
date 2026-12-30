within Rumoca.Rendering;
model WaterSprayPixel "Soft edge and illumination of an airborne droplet"
  input Real discEast,discNorth,visibility,sunUp;
  output Real red,green,blue,opacity;
protected
  Real fade,light;
equation
  fade=max(0,1-discEast^2-discNorth^2);
  light=.045+.955*min(1,max(0,(sunUp+.115)/.35));
  red=.88*light;
  green=.95*light;
  blue=light;
  opacity=visibility*fade^2;
end WaterSprayPixel;
