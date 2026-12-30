within Rumoca.Rendering;
model SkyVeil "Lunar disk and wind-advected high cloud. Add to the clear sky and stars scaled by through."
  input Real rayUp, moonUp, moonCosine, phase, day, lunarSample, high, broad, medium, small, fine;
  output Real red, green, blue, through;
protected
  Real limb, horizon, lunar, field, cloud, highAngle, cover;
equation
  limb=min(1,max(0,(moonCosine-0.999975)/0.000023));
  horizon=min(1,max(0,moonUp/0.025));
  lunar=phase*limb*limb*(3-2*limb)*horizon*horizon*(3-2*horizon)*(0.65+0.35*lunarSample);
  field=0.53*broad+0.27*medium+0.13*small+0.07*fine;
  cloud=min(1,max(0,(field-0.21)/0.58));
  highAngle=min(1,max(0,(rayUp-0.04)/0.34));
  cover=0.64*high*cloud*cloud*(3-2*cloud)*highAngle*highAngle*(3-2*highAngle);
  through=1-cover;
  red=through*lunar*0.72+cover*(0.004+day*0.87);
  green=through*lunar*0.81+cover*(0.006+day*0.91);
  blue=through*lunar+cover*(0.009+day*0.92);
end SkyVeil;
