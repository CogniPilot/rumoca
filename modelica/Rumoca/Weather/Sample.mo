// SPDX-License-Identifier: Apache-2.0
within Rumoca.Weather;
model Sample "Convert a weather snapshot to physical and render inputs"
  input Real east(unit="m/s"), north(unit="m/s");
  input Real rain, snow "Precipitation in mm/h water equivalent";
  input Real hail "Hail in mm/h water equivalent";
  input Real visibility(unit="m") "Visibility before precipitation";
  input Real low, middle, high "Fractional cloud coverage by layer";
  input Real utc "Seconds on the Unix UTC timeline";
  input Real latitude, longitude "Observer position in degrees";
  output Real speed(unit="m/s"), bearing(unit="rad") "Wind vector in polar ENU coordinates";
  output Real snowMix, precipitationGain, cloudCover, storm;
  output Real opticalRange(unit="m") "Combined visual range in fog and precipitation";
  output Real stormStrength "Cloud and lightning activity";
  output Real sunEast, sunNorth, sunUp "Low precision solar direction in ENU";
protected
  constant Real rad=Rumoca.Astronomy.pi/180;
  Real days, anomaly, solarLongitude, obliquity, declination, rightAscension, hourAngle, phi;
equation
  speed=sqrt(east^2+north^2);
  bearing=atan2(north,east);
  snowMix=max(0,snow)/max(1e-6,rain+snow+hail);
  precipitationGain=min(1,sqrt(max(0,rain+snow+hail)/18));
  cloudCover=1-(1-low)*(1-middle)*(1-high);
  stormStrength=min(1,max(rain/18,hail/4));
  storm=noEvent(if rain>=4 or snow>=2 or hail>0 or low>=0.85 then 1 else 0);
  // Inverse visibility adds with extinction. Coefficients approximate visual falloff.
  opticalRange=1/(1/max(1,visibility)+max(0,rain)^0.65/23000+max(0,snow)/3500+max(0,hail)/7000);
  days=utc/86400-10957.5;
  anomaly=(357.529+0.98560028*days)*rad;
  solarLongitude=(280.459+0.98564736*days+1.915*sin(anomaly)+0.020*sin(2*anomaly))*rad;
  obliquity=(23.439-0.00000036*days)*rad;
  declination=asin(sin(obliquity)*sin(solarLongitude));
  rightAscension=atan2(cos(obliquity)*sin(solarLongitude),cos(solarLongitude));
  hourAngle=(280.46061837+360.98564736629*days+longitude)*rad-rightAscension;
  phi=latitude*rad;
  sunEast=-cos(declination)*sin(hourAngle);
  sunNorth=sin(declination)*cos(phi)-cos(declination)*sin(phi)*cos(hourAngle);
  sunUp=sin(declination)*sin(phi)+cos(declination)*cos(phi)*cos(hourAngle);
  annotation(Documentation(info="<html>
<p>Wind bearing is the direction of motion in radians measured from east toward north. It
has no physical meaning in calm air. Use degrees for latitude and longitude, Unix
seconds for UTC, and mm/h of liquid equivalent for precipitation.</p>
<p>Cloud cover is one minus the product of the clear fractions. Two half-covered layers
and one clear layer give 0.75 total cover. Optical range combines the supplied
visibility with estimated precipitation losses.</p>
</html>"));
end Sample;
