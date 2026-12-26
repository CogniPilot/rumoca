// SPDX-License-Identifier: Apache-2.0
within Rumoca.Weather;
model Sample "Convert a weather snapshot to physical and render inputs"
  input Real east(unit="m/s"), north(unit="m/s");
  input Real rain, snow "Precipitation in mm/h water equivalent";
  input Real low, middle, high "Fractional cloud coverage by layer";
  input Real utc "Seconds on the Unix UTC timeline";
  input Real latitude, longitude "Observer position in degrees";
  output Real speed(unit="m/s"), bearing(unit="rad") "Wind vector in polar ENU coordinates";
  output Real snowMix, precipitationGain, cloudCover, storm;
  output Real sunEast, sunNorth, sunUp "Low precision solar direction in ENU";
protected
  constant Real rad=Modelica.Constants.pi/180;
  Real days, anomaly, solarLongitude, obliquity, declination, rightAscension, hourAngle, phi;
equation
  speed=sqrt(east^2+north^2);
  bearing=atan2(north,east);
  snowMix=noEvent(if snow>rain then 1 else 0);
  precipitationGain=min(1,sqrt(max(0,rain+snow)/18));
  cloudCover=1-(1-low)*(1-middle)*(1-high);
  storm=noEvent(if rain>=4 or snow>=2 or low>=0.85 then 1 else 0);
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
end Sample;
