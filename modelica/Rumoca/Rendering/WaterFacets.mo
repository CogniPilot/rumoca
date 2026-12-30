within Rumoca.Rendering;
model WaterFacets "Directional wave slopes and short wind ripples on a flat or displaced mesh"
  input Real east, north, clock_s, windEast, windNorth, range_m;
  input Real deDx,dnDx,deDy,dnDy "Ground-plane footprint of a display pixel in metres";
  output Real eastSlope, northSlope;
protected
  Real speed, dx, dy, x, y, gust, detail, micro, swell, a, b, c, d, e, f, along, across;
  Real duDx,duDy,dvDx,dvDy,width2,packet,spread,crossSea;
  WaterGrain group(east=.068*x+.023*y-.16*clock_s,north=.031*x-.095*y-.046*clock_s);
equation
  speed=sqrt(windEast*windEast+windNorth*windNorth);
  dx=windEast/max(0.001,speed);
  dy=windNorth/max(0.001,speed);
  duDx=dx*deDx+dy*dnDx;
  duDy=dx*deDy+dy*dnDy;
  dvDx=dx*dnDx-dy*deDx;
  dvDy=dx*dnDy-dy*deDy;
  x=east*dx+north*dy;
  y=north*dx-east*dy;
  detail=1/(1+range_m*range_m/22500);
  micro=1/(1+range_m*range_m/625);
  // Finite wave groups break the infinite straight crests on a broad bay.
  // The phase spread and gusts fade when one pixel spans multiple groups.
  width2=duDx^2+duDy^2+dvDx^2+dvDy^2;
  spread=1/(1+.019*width2);
  packet=spread*group.amplitude;
  gust=.84+spread*(.09*cos(.239*x-.19*y-.71*clock_s)+.07*sin(.37*y+.52*x-.31*clock_s))+.34*packet;
  swell=min(1.4,0.086*speed+0.15*min(1,speed));
  // Filter each wave in its own direction before the nonlinear sky reflection.
  a=.047*cos(.42*x+.24*y-2.16*clock_s+5.8*packet)
    *exp(-.18*((.42*duDx+.24*dvDx)^2+(.42*duDy+.24*dvDy)^2+.055*width2));
  crossSea=.038*cos(.29*x-.34*y-2.09*clock_s-4.1*packet)
    *exp(-.18*((.29*duDx-.34*dvDx)^2+(.29*duDy-.34*dvDy)^2+.039*width2));
  b=0.058*cos(0.64*x-0.91*y-3.3*clock_s+7.8*packet)
    *exp(-0.18*((0.64*duDx-0.91*dvDx)^2+(0.64*duDy-0.91*dvDy)^2+.14*width2));
  c=0.041*cos(2.49*x-0.58*y-5.01*clock_s-9.6*packet)
    *exp(-0.18*((2.49*duDx-0.58*dvDx)^2+(2.49*duDy-0.58*dvDy)^2));
  d=0.034*cos(3.41*x+2.21*y-6.32*clock_s+1.6*sin(0.87*x-0.4*clock_s))
    *exp(-0.18*((3.41*duDx+2.21*dvDx)^2+(3.41*duDy+2.21*dvDy)^2));
  e=0.034*cos(12.8*x-6.3*y-11.8*clock_s+1.6*sin(3.1*y+0.94*x-2.8*clock_s))
    *exp(-0.18*((12.8*duDx-6.3*dvDx)^2+(12.8*duDy-6.3*dvDy)^2));
  f=0.022*cos(7.9*x+17.72*y-13.8*clock_s+1.4*cos(4.2*x-5.8*y-1.3*clock_s))
    *exp(-0.18*((7.9*duDx+17.72*dvDx)^2+(7.9*duDy+17.72*dvDy)^2));
  along=swell*gust*(a+.72*crossSea+0.6*b+detail*(c+d)+micro*(e+0.4*f));
  across=swell*gust*(0.57*a-.84*crossSea-0.82*b+detail*(-0.23*c+0.65*d)+micro*(-0.5*e+f));
  eastSlope=along*dx-across*dy;
  northSlope=along*dy+across*dx;
end WaterFacets;
