within Rumoca;
package Astronomy "Ephemerides, celestial reference frames and observer coordinates"
  constant Real pi = 2*asin(1.0);

  constant Real J2000 = 2451545.0 "Julian date of the J2000.0 epoch";
  constant Real arcsecond = Rumoca.Astronomy.pi/648000;

  function earthTime "UT1 and TT days from J2000 for an ordinary UTC timestamp"
    input Real utcUnixSeconds "UTC seconds since 1970-01-01, excluding leap seconds";
    input Real ut1MinusUtc_s "Earth orientation correction from IERS";
    input Real taiMinusUtc_s "Leap-second offset for the input date";
    output Real ut1Days;
    output Real ttDays;
  algorithm
    ut1Days := (utcUnixSeconds + ut1MinusUtc_s)/86400 - 10957.5;
    ttDays := (utcUnixSeconds + taiMinusUtc_s + 32.184)/86400 - 10957.5;
    annotation(Documentation(info="<html>
<p>Supply an ordinary Unix timestamp in seconds and the signed offsets UT1 minus UTC and
TAI minus UTC in seconds for that date. The function adds 32.184 s to TAI to obtain
terrestrial time (TT). A Unix timestamp cannot distinguish a leap second.</p>
<p>Use the first result for
<a href=\"modelica://Rumoca.Astronomy.earthRotationAngle\">earthRotationAngle</a> and
both results, in order, for
<a href=\"modelica://Rumoca.Astronomy.greenwichMeanSiderealTime\">greenwichMeanSiderealTime</a>.</p>
</html>"));
  end earthTime;

  function earthRotationAngle "IAU 2000 Earth rotation angle (IERS Conventions 2010, equation 5.15)"
    input Real ut1Days "UT1 days from J2000.0";
    output Real angle(unit="rad");
  algorithm
    angle := 2*Rumoca.Astronomy.pi*mod(mod(ut1Days,1) + 0.7790572732640 +
      0.00273781191135448*ut1Days,1);
    annotation(Documentation(info="<html>
<p>The argument counts UT1 days from J2000, including the fractional day. The result
wraps into [0, 2&pi;) radians. At day zero the angle is 0.7790572732640 turns. Use
<a href=\"modelica://Rumoca.Astronomy.greenwichMeanSiderealTime\">greenwichMeanSiderealTime</a>
when the reference is the mean equinox of date.</p>
</html>"));
  end earthRotationAngle;

  function greenwichMeanSiderealTime "IAU 2006 Greenwich mean sidereal time"
    input Real ut1Days "UT1 days from J2000.0";
    input Real ttDays "TT days from J2000.0";
    output Real angle(unit="rad");
  protected
    Real t = ttDays/36525;
    Real precession = 0.014506+t*(4612.156534+t*(1.3915817+t*(-0.00000044
      +t*(-0.000029956-t*0.0000000368))));
  algorithm
    angle := mod(earthRotationAngle(ut1Days) + arcsecond*precession,2*Rumoca.Astronomy.pi);
    annotation(Documentation(info="<html>
<p>Pass UT1 days for Earth rotation and terrestrial time (TT) days for precession, both
measured from J2000. The output is a mean angle in radians, wrapped to one turn. It
omits nutation.</p>
</html>"));
  end greenwichMeanSiderealTime;

  function meanEquatorOfDate "IAU 2006 frame bias and precession from GCRS to the mean equator of date"
    input Real ttDays "TT days from J2000.0";
    output Real rotation[3,3];
  protected
    Real t = ttDays/36525;
    Real gamma = arcsecond*(-0.052928+t*(10.556378+t*(0.4932044+
      t*(-0.00031238+t*(-0.000002788+t*0.000000026)))));
    Real phi = arcsecond*(84381.412819+t*(-46.811016+t*(0.0511268+
      t*(0.00053289+t*(-0.00000044-t*0.0000000176)))));
    Real psi = arcsecond*(-0.041775+t*(5038.481484+t*(1.5584175+
      t*(-0.00018522+t*(-0.000026452-t*0.0000000148)))));
    Real eps = arcsecond*(84381.406+t*(-46.836769+t*(-0.0001831+
      t*(0.00200340+t*(-0.000000576-t*0.0000000434)))));
  algorithm
    rotation := frameRotationX(-eps)*frameRotationZ(-psi)*frameRotationX(phi)*frameRotationZ(gamma);
    annotation(Documentation(info="<html>
<p>Multiply this matrix by a direction column in the geocentric celestial reference
system to express it in the mean frame of date. Supply TT days since J2000. The
function converts days to Julian centuries internally and includes frame bias even at
day zero.</p>
</html>"));
  end meanEquatorOfDate;

  function catalogToEnu "Rotate ICRF catalog directions into the observer's mean local sky"
    input Real ut1Days "UT1 days from J2000.0";
    input Real ttDays "TT days from J2000.0";
    input Geodesy.GeodeticOrigin observer;
    output Real rotation[3,3] "Mean frame, without nutation, polar motion, or refraction";
  algorithm
    rotation := Geodesy.ecefToEnuRotation(observer)*
      frameRotationZ(greenwichMeanSiderealTime(ut1Days,ttDays))*meanEquatorOfDate(ttDays);
    annotation(Documentation(info="<html>
<p>Pass the two day counts from
<a href=\"modelica://Rumoca.Astronomy.earthTime\">earthTime</a> and a
<a href=\"modelica://Rumoca.Geodesy.GeodeticOrigin\">GeodeticOrigin</a>. Each row of the
result is a local axis expressed in the catalog frame. Dot the third row with a unit
direction to obtain the sine of its mean elevation.</p>
<p>The rotation omits nutation, polar motion and atmospheric refraction. It describes a
direction, so changing the observer height alone does not introduce parallax.</p>
</html>"));
  end catalogToEnu;

  function spkType2State "Evaluate a JPL SPK type 2 Chebyshev position record and its derivative"
    input Real tdb_s "Target time in seconds from J2000 TDB";
    input Real midpoint_s "Record midpoint in seconds from J2000 TDB";
    input Real radius_s "Record half-duration in seconds";
    input Real coefficients[3,:] "Cartesian Chebyshev coefficients in km, by axis then degree";
    output Real position[3](each unit="m");
    output Real velocity[3](each unit="m/s");
  protected
    Real x;
  algorithm
    assert(size(coefficients,2)>0,"An SPK record must contain a coefficient for each axis");
    assert(radius_s > 0 and abs(tdb_s-midpoint_s) <= radius_s,"TDB time is outside the SPK record");
    x := (tdb_s-midpoint_s)/radius_s;
    for axis in 1:3 loop
      (position[axis],velocity[axis]) := spkType2Axis(x,radius_s,coefficients,axis);
    end for;
    annotation(Documentation(info="<html>
<p>Supply one decoded record. Each row holds one Cartesian component in kilometres,
starting with the constant coefficient. The time and midpoint are TDB seconds from
J2000. The positive half-duration and time offset must satisfy <code>abs(tdb_s -
midpoint_s) &lt;= radius_s</code>.</p>
<p>For a two-second half-duration and coefficients <code>[1,2; 0,0; 0,0]</code>, the
midpoint position is {1000,0,0} m and the velocity is {1000,0,0} m/s. The linear term
describes the change over one half-duration.</p>
</html>"));
  end spkType2State;

  function spkType2Axis "Evaluate one axis of an already validated JPL SPK type 2 record"
    input Real x "Normalized record time from -1 to 1";
    input Real radius_s "Positive record half-duration in seconds";
    input Real coefficients[3,:] "Nonempty Cartesian coefficients in km, by axis then degree";
    input Integer axis "Cartesian axis from 1 to 3";
    output Real position(unit="m");
    output Real velocity(unit="m/s");
  protected
    Real value,slope,value1=0,value2=0,slope1=0,slope2=0;
  algorithm
    for k in size(coefficients,2):-1:2 loop
      value := coefficients[axis,k]+2*x*value1-value2;
      slope := 2*value1+2*x*slope1-slope2;
      value2 := value1;
      value1 := value;
      slope2 := slope1;
      slope1 := slope;
    end for;
    position := 1000*(coefficients[axis,1]+x*value1-value2);
    velocity := 1000*(value1+x*slope1-slope2)/radius_s;
    annotation(Documentation(info="<html>
<p>Use this helper only after checking the record bounds. Pass <code>x = (tdb_s -
midpoint_s)/radius_s</code> in [-1,1] and an axis index from 1 to 3. The derivative is
with respect to seconds.
<a href=\"modelica://Rumoca.Astronomy.spkType2State\">spkType2State</a> checks the time
interval and evaluates all three axes.</p>
</html>"));
  end spkType2Axis;

  function chartCoordinates "ICRF direction to atlas coordinates measured from the upper-left"
    input Real direction[3] "Nonzero vector in the atlas reference frame";
    output Real uv[2] "Right ascension increases leftward from the horizontal centre";
  protected
    Real radial;
    Real ra;
  algorithm
    radial := sqrt(direction[1]^2 + direction[2]^2);
    assert(radial > 0 or direction[3] <> 0, "A celestial direction must be nonzero");
    ra := if radial == 0 then 0 else atan2(direction[2], direction[1]);
    uv := {mod(0.5-ra/(2*Rumoca.Astronomy.pi),1),
      0.5-atan2(direction[3],radial)/Rumoca.Astronomy.pi};
    annotation(Documentation(info="<html>
<p>The input can have any nonzero length. The returned fractions count rightward and
downward from the top left. The direction {1,0,0} maps to {0.5,0.5}. At either pole
the function chooses zero right ascension and thus a horizontal coordinate of 0.5.</p>
</html>"));
  end chartCoordinates;

protected
  function frameRotationX
    input Real angle;
    output Real rotation[3,3];
  algorithm
    rotation := [1,0,0; 0,cos(angle),sin(angle); 0,-sin(angle),cos(angle)];
  end frameRotationX;

  function frameRotationZ
    input Real angle;
    output Real rotation[3,3];
  algorithm
    rotation := [cos(angle),sin(angle),0; -sin(angle),cos(angle),0; 0,0,1];
  end frameRotationZ;
  annotation(Documentation(info="<html>
<p>To find a star in the local sky, use
<a href=\"modelica://Rumoca.Astronomy.CatalogStar\">CatalogStar</a> for its inertial
direction and <a href=\"modelica://Rumoca.Astronomy.catalogToEnu\">catalogToEnu</a> for
the rotation into east, north and up. Multiply the rotation matrix by the direction
column. A positive third component places the star above the mean horizon.</p>
<p>Time scales matter. <a href=\"modelica://Rumoca.Astronomy.earthTime\">earthTime</a>
returns days from J2000, while
<a href=\"modelica://Rumoca.Astronomy.spkType2State\">spkType2State</a> takes
barycentric dynamical time (TDB) in seconds from J2000. Supply the time corrections
and decoded ephemeris data yourself.</p>
</html>"));
end Astronomy;
