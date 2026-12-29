within Rumoca.Rendering;
model WaterBubbles "Advected bubble coverage across the bow wave and stern trails"
  input Real east,north,seconds,aeration,pixel,sunUp,viewUp;
  output Real red,green,blue,opacity;
protected
  Real x=east+.13*seconds;
  Real y=north-.08*seconds;
  WaterGrain large(east=3.7*x,north=3.7*y);
  WaterGrain medium(east=15*x+1.7*large.amplitude,north=15*y+.75*seconds);
  WaterGrain fine(east=71*x-seconds,north=71*y+3*medium.amplitude);
  WaterFoam cover(large=large.amplitude,medium=medium.amplitude,fine=fine.amplitude,
    aeration=aeration,pixel=pixel,sunUp=sunUp,viewUp=viewUp);
equation
  red=cover.red;
  green=cover.green;
  blue=cover.blue;
  opacity=cover.opacity;
end WaterBubbles;
