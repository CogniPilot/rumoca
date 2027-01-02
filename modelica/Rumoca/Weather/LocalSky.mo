// SPDX-License-Identifier: Apache-2.0
within Rumoca.Weather;
block LocalSky "Earth sky frame evaluated at display cadence, independent of the physics step"
  input Real utc "Unix time in UTC";
  input Real latitude, longitude "Degrees, positive north and east";
  input Real east_m, north_m "Observer position in the world tangent plane";
  output Real observerLat, observerLon;
  input Real ut1MinusUtc(unit="s"), taiMinusUtc(unit="s");
  output Real eastX, eastY, eastZ "ICRF to observer east";
  output Real northX, northY, northZ "ICRF to observer north";
  output Real upX, upY, upZ "ICRF to observer zenith";
  output Real tdb(unit="s") "Approximate barycentric time relative to J2000";

  function orientation "Scalar ports for the native and browser players"
    input Real utc, latitude, longitude, ut1MinusUtc, taiMinusUtc, east_m, north_m;
    output Real e1, e2, e3, n1, n2, n3, u1, u2, u3, epoch, lat, lon;
  protected
    Real ut1Days, ttDays, location[2];
    Real rotation[3,3], anomaly;
  algorithm
    (ut1Days,ttDays):=Rumoca.Astronomy.earthTime(utc,ut1MinusUtc,taiMinusUtc);
    location:=Rumoca.Geodesy.localNorthEastToLatLon(latitude,longitude,north_m,east_m);
    lat:=location[1];
    lon:=location[2];
    rotation:=Rumoca.Astronomy.catalogToEnu(ut1Days,ttDays,Rumoca.Geodesy.GeodeticOrigin(lat,lon,0));
    e1:=rotation[1,1];
    e2:=rotation[1,2];
    e3:=rotation[1,3];
    n1:=rotation[2,1];
    n2:=rotation[2,2];
    n3:=rotation[2,3];
    u1:=rotation[3,1];
    u2:=rotation[3,2];
    u3:=rotation[3,3];
    anomaly:=(357.53+0.9856003*ttDays)*Rumoca.Astronomy.pi/180;
    epoch:=86400*ttDays+0.001658*sin(anomaly)+0.000014*sin(2*anomaly);
    annotation(Documentation(info="<html>
<p>This function returns the east, north and up rows in order, followed by approximate
TDB seconds from J2000 and observer latitude and longitude in degrees. Supply the east
offset before the north offset. The function reverses that order when calling
<a href=\"modelica://Rumoca.Geodesy.localNorthEastToLatLon\">localNorthEastToLatLon</a>.</p>
</html>"));
  end orientation;
equation
  (eastX,eastY,eastZ,northX,northY,northZ,upX,upY,upZ,tdb,observerLat,observerLon)=
    orientation(utc,latitude,longitude,ut1MinusUtc,taiMinusUtc,east_m,north_m);
  annotation(Documentation(info="<html>
<p>Supply Unix UTC seconds, time offsets in seconds and the origin latitude and longitude
in degrees. The observer displacement is east then north in metres. The three output
rows rotate inertial directions into local east, north and up. The caller sets the
sampling cadence.</p>
<p>The approximate TDB output in seconds from J2000 can be used with
<a href=\"modelica://Rumoca.Weather.PlanetQuery\">PlanetQuery</a> after selecting the
matching record.</p>
</html>"));
end LocalSky;
