within Rumoca;
package Astronomy "Ephemerides, celestial reference frames and observer coordinates"
  extends Modelica.Icons.Package;

  constant Real J2000 = 2451545.0 "Julian date of the J2000.0 epoch";
  constant Real arcsecond = Modelica.Constants.pi/648000;

  function earthTime "UT1 and TT days from J2000 for an ordinary UTC timestamp"
    input Real utcUnixSeconds "UTC seconds since 1970-01-01, excluding leap seconds";
    input Real ut1MinusUtc_s "Earth orientation correction from IERS";
    input Real taiMinusUtc_s "Leap-second offset for the input date";
    output Real ut1Days;
    output Real ttDays;
  algorithm
    ut1Days := (utcUnixSeconds + ut1MinusUtc_s)/86400 - 10957.5;
    ttDays := (utcUnixSeconds + taiMinusUtc_s + 32.184)/86400 - 10957.5;
  end earthTime;

  function earthRotationAngle "IAU 2000 Earth rotation angle (IERS Conventions 2010, equation 5.15)"
    input Real ut1Days "UT1 days from J2000.0";
    output Real angle(unit="rad");
  algorithm
    angle := 2*Modelica.Constants.pi*mod(mod(ut1Days,1) + 0.7790572732640 +
      0.00273781191135448*ut1Days,1);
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
    angle := mod(earthRotationAngle(ut1Days) + arcsecond*precession,2*Modelica.Constants.pi);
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
  end meanEquatorOfDate;

  function catalogToEnu "Rotate ICRF catalog directions into the observer's mean local sky"
    input Real ut1Days "UT1 days from J2000.0";
    input Real ttDays "TT days from J2000.0";
    input Geodesy.GeodeticOrigin observer;
    output Real rotation[3,3] "Mean frame, without nutation, polar motion, or refraction";
  algorithm
    rotation := Geodesy.ecefToEnuRotation(observer)*
      frameRotationZ(greenwichMeanSiderealTime(ut1Days,ttDays))*meanEquatorOfDate(ttDays);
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
    uv := {mod(0.5-ra/(2*Modelica.Constants.pi),1),
      0.5-atan2(direction[3],radial)/Modelica.Constants.pi};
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
end Astronomy;
