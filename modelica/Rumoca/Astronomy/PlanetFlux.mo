within Rumoca.Astronomy;
model PlanetFlux "Apparent Johnson V flux for planets viewed from Earth"
  // Mallama and Hilton (2018), Earth-view phase laws, mean Mars
  // albedo. J2000 pole orientations and rates from NAIF pck00011.
  input Real planet "Mercury through Neptune, excluding Earth, indexed from zero";
  input Real centuries "TDB centuries from J2000";
  input Real x, y, z "Observer to planet in ICRF AU";
  input Real u, v, w "Sun to planet in ICRF AU";
  output Real magnitude, flux;
protected
  constant Real rad=Rumoca.Astronomy.pi/180;
  Real r,d,a,ra,dec,bEarth,bSun,ring,latitude,absoluteV;
  Real mercury,venus,mars,jupiter,saturn,uranus,neptune;
equation
  d=sqrt(x*x+y*y+z*z);
  r=sqrt(u*u+v*v+w*w);
  a=acos(min(1,max(-1,(x*u+y*v+z*w)/max(1e-12,r*d))))/rad;
  ra=rad*noEvent(if planet<4.5 then 40.589-0.036*centuries else 257.311);
  dec=rad*noEvent(if planet<4.5 then 83.537-0.004*centuries else -15.175);
  bEarth=asin(min(1,max(-1,((x*cos(ra)+y*sin(ra))*cos(dec)+z*sin(dec))/max(d,1e-12))));
  bSun=asin(min(1,max(-1,((u*cos(ra)+v*sin(ra))*cos(dec)+w*sin(dec))/max(r,1e-12))));
  ring=sin(sqrt(max(0,bEarth*bSun)));
  latitude=(abs(bEarth)+abs(bSun))/(2*rad);
  mercury=-0.613+a*(0.063280+a*(-0.0016336+a*(3.3644e-5+a*(-3.4265e-7+a*(1.6893e-9-3.0334e-12*a)))));
  venus=noEvent(if a<=163.7 then -4.384+a*(-0.001044+a*(0.0003687+a*(-2.814e-6+8.938e-9*a)))
    else 236.05828+a*(-2.81914+0.00839034*a));
  mars=-1.601+a*(0.02267-0.0001302*a);
  jupiter=-9.395+a*(-0.00037+0.000616*a);
  saturn=-8.914-1.825*ring+0.026*a-0.378*ring*exp(-2.25*a);
  uranus=-7.110-0.00084*latitude;
  neptune=-7-0.0054*min(0,max(-20,centuries*100));
  absoluteV=noEvent(if planet<0.5 then mercury elseif planet<1.5 then venus
    elseif planet<2.5 then mars elseif planet<3.5 then jupiter elseif planet<4.5 then saturn
    elseif planet<5.5 then uranus else neptune);
  magnitude=5*log(max(1e-12,r*d))/log(10)+absoluteV;
  flux=exp(-0.4*log(10)*magnitude);
  annotation(Documentation(info="<html>
<p>Use indices 0 through 6 in order from Mercury to Neptune, skipping Earth. Both input
vectors point toward the planet. Use astronomical units for their components and TDB
centuries from J2000 for time. The model combines distance and phase terms to estimate
apparent magnitude. A magnitude of zero corresponds to unit relative flux.</p>
</html>"));
end PlanetFlux;
