within Rumoca.Astronomy;
model CatalogStar "Hipparcos astrometry and relative flux before the atmosphere"
  input Real raDeg, decDeg "ICRS direction at J1991.25";
  input Real muAlphaStar, muDelta "Proper motion in mas/year including the cosine of declination";
  input Real julianYear;
  input Real magnitude "Johnson V";
  input Real bv "Johnson B minus V";
  output Real x, y, z "Unit direction in the inertial frame";
  output Real flux "Flux relative to magnitude zero";
  output Real red, green, blue "Linear RGB contributions normalized to V brightness";
protected
  Real a, d, t, norm, dx, dy, dz;
  Real index, temperature, white, r, g, b, scale;
equation
  a=raDeg*Rumoca.Astronomy.pi/180;
  d=decDeg*Rumoca.Astronomy.pi/180;
  t=(julianYear-1991.25)*arcsecond/1000;
  dx=cos(d)*cos(a)-t*(muAlphaStar*sin(a)+muDelta*cos(a)*sin(d));
  dy=cos(d)*sin(a)+t*(muAlphaStar*cos(a)-muDelta*sin(a)*sin(d));
  dz=sin(d)+t*muDelta*cos(d);
  norm=sqrt(dx*dx+dy*dy+dz*dz);
  x=dx/norm;
  y=dy/norm;
  z=dz/norm;
  flux=exp(-0.4*log(10)*magnitude);
  // Ballesteros (2012), followed by three narrow spectral bands relative to daylight white.
  index=min(2.1,max(-0.37,bv));
  temperature=4600*(1/(0.92*index+1.7)+1/(0.92*index+0.62));
  white=6504;
  r=(exp(23206/white)-1)/(exp(23206/temperature)-1);
  g=(exp(26160/white)-1)/(exp(26160/temperature)-1);
  b=(exp(31278/white)-1)/(exp(31278/temperature)-1);
  scale=flux/(0.2126*r+0.7152*g+0.0722*b);
  red=r*scale;
  green=g*scale;
  blue=b*scale;
  annotation(Documentation(info="<html>
<p>Enter the J1991.25 catalog angles in degrees and proper motions in milliarcseconds per
year. The right ascension component already includes the cosine of declination. Use
the output unit vector for geometry and the linear RGB values for approximate colour.</p>
<p>A magnitude increase of five divides the relative flux by 100. Atmospheric effects can
be applied separately with
<a href=\"modelica://Rumoca.Atmosphere.Earth.starScintillation\">starScintillation</a>.</p>
</html>"));
end CatalogStar;
