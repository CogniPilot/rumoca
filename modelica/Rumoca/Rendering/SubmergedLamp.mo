within Rumoca.Rendering;
package SubmergedLamp "Single scattering along finite viewing rays in turbid water"
  model LampRange "Contribution of each light to a point on the surface"
    input Real x,y,originX,originY,beam,glow,under;
    output Real light,fixture;
  protected
    Real d2;
  equation
    d2=(x-originX)*(x-originX)+(y-originY)*(y-originY);
    light=if noEvent(beam>=.5 and d2<=2025 and under<=.5) then 1 else 0;
    fixture=if noEvent(glow>.5 and d2<120) then 1 else 0;
  end LampRange;

  model LampSurface "Gaussian scattering at the interface under one hull lamp"
    input Real x,y,z,cx,cy,cz,rx,ry,rz,weight,side;
    output Real scatter;
  protected
    Real dx,dy,dz;
  equation
    dx=(x-cx)/rx;
    dy=(y-side*cy)/ry;
    dz=(z-cz)/rz;
    scatter=weight*exp(-.5*(dx*dx+dy*dy+dz*dz));
  end LampSurface;

  model LampAim "Position of a swivelling searchlight and its falloff on the water"
    input Real bearing,elevation,pivotX,pivotY,pivotZ,x,y,z;
    output Real lensX,lensY,lensZ,gain;
  protected
    Real a,b,c,dx,dy,dz,distance_m;
    SurfaceDetail.Ramp cone(value=(dx*a+dy*b+dz*c)/max(.01,distance_m),lower=.953,upper=.996);
  equation
    a=cos(bearing)*cos(elevation);
    b=sin(bearing)*cos(elevation);
    c=-sin(elevation);
    lensX=pivotX+.097*a;
    lensY=pivotY+.097*b;
    lensZ=pivotZ+.097*c;
    dx=x-lensX;
    dy=y-lensY;
    dz=z-lensZ;
    distance_m=sqrt(dx*dx+dy*dy+dz*dz);
    gain=cone.fraction/(1+.018*distance_m*distance_m);
  end LampAim;

  model LampSurfaceColor "Direct cone and warm hull light with daylight exposure"
    input Real daylight,under,glow,directBeam;
    output Real red,green,blue;
  protected
    Real sun,lamp;
  equation
    sun=.86-.63*daylight;
    lamp=glow*(if noEvent(under>.5) then .12 else 1);
    red=sun*(1.19*lamp+directBeam);
    green=sun*(.56*lamp+.91*directBeam);
    blue=sun*(.095*lamp+.69*directBeam);
  end LampSurfaceColor;

  model LampClip "Window coordinates and sampled depth in the projector clip convention"
    input Real u,v,depth;
    output Real x,y,z;
  equation
    x=2*u-1;
    y=2*v-1;
    z=2*depth-1;
  end LampClip;

  model LampSight "Unit eye ray and first surface distance from the inverse projection"
    input Real x,y,z,w;
    output Real dx,dy,dz,distance_m;
  protected
    Real a,b,c,scale;
  equation
    a=x/w;
    b=y/w;
    c=z/w;
    distance_m=sqrt(a*a+b*b+c*c);
    scale=1/max(1e-12,distance_m);
    dx=a*scale;
    dy=b*scale;
    dz=c*scale;
  end LampSight;

  model LampSunVisible "Skip shaft sampling when the sun is too dim"
    input Real steps,sun;
    output Real active;
  equation
    active=noEvent(if steps>0 and sun>.001 then 1 else 0);
  end LampSunVisible;

  model LampSunPath "Jitter the integration interval and stop at the first surface"
    input Real distance_m,rayUp,sea,eyeUp,steps,pixelX,pixelY;
    output Real ds,jitter;
  protected
    Real span,seed,phase;
  equation
    span=min(20,distance_m);
    ds=(if noEvent(rayUp>.001) then min(span,max(0,sea-eyeUp)/max(.001,rayUp)) else span)/max(1,steps);
    seed=.06711*pixelX+.00584*pixelY;
    phase=52.9829*(seed-noEvent(floor(seed)));
    jitter=.5+.48*(phase-noEvent(floor(phase))-.5);
  end LampSunPath;

  model LampPoint "A point on a unit ray in the integration frame"
    input Real originX,originY,originZ,dx,dy,dz,distance_m;
    output Real x,y,z;
  equation
    x=originX+distance_m*dx;
    y=originY+distance_m*dy;
    z=originZ+distance_m*dz;
  end LampPoint;

  model LampSunSample "One jittered quadrature point on the world ray"
    input Real originX,originY,originZ,dx,dy,dz,ds,jitter,index;
    output Real x,y,z,distance_m;
  protected
    LampPoint point(originX=originX,originY=originY,originZ=originZ,dx=dx,dy=dy,dz=dz,distance_m=distance_m);
  equation
    distance_m=ds*(index+jitter);
    x=point.x;
    y=point.y;
    z=point.z;
  end LampSunSample;

  model LampFluxSite "Sample the blurred caustic field in the same coordinates as the harbor floor"
    input Real east,north,shiftX,shiftY;
    output Real u,v,mip;
  protected
    HarborField.ShoreFluxSite site(x=east,y=north,shiftX=shiftX,shiftY=shiftY);
  equation
    u=site.u;
    v=site.v;
    mip=2.2;
  end LampFluxSite;

  model LampRefract "Refract a sun ray back to the caustic texture plane"
    input Real x,y,z,sea,rayE,rayN,rayUp;
    output Real east,north,depth;
  protected
    Real scale;
  equation
    depth=max(0,sea-z);
    scale=depth/max(.05,-rayUp);
    east=x-rayE*scale;
    north=y-rayN*scale;
  end LampRefract;

  model LampShaft "Surface illumination attenuated by water along both paths"
    input Real distance_m,depth,flux,receiver,blocker;
    output Real scatter;
  equation
    scatter=if noEvent(receiver<=blocker) then exp(-.13*distance_m-.08*depth)*(.10+min(2.9,5*flux)) else 0;
  end LampShaft;

  model LampShaftColor "Strong forward scattering near the refracted sun"
    input Real dx,dy,dz,waterX,waterY,waterZ,sun,ds,scatter;
    output Real red,green,blue;
  protected
    Real mu,gain;
  equation
    mu=max(0,-(dx*waterX+dy*waterY+dz*waterZ));
    gain=sun*ds*scatter*(.22+.8*mu^6+3.5*mu^48);
    red=.024*gain;
    green=.081*gain;
    blue=.105*gain;
  end LampShaftColor;

  model Clip "Clip an interval to the nonnegative side of an affine function"
    input Real first,last,intercept,rate;
    output Real lower,upper;
  protected
    Real root;
  equation
    root=-intercept/(if noEvent(abs(rate)<1e-6) then 1 else rate);
    lower=if noEvent(rate>=1e-6) then max(first,root) else first;
    upper=if noEvent(rate<=-1e-6) then min(last,root)
      else if noEvent(abs(rate)<1e-6 and intercept<0) then -1 else last;
  end Clip;

  model LampEnvelope "Restrict the hull field to submerged nearby water"
    input Real x,y,z,dx,dy,dz,distance_m;
    output Real first,last;
  protected
    Real t,e,n,h;
    Clip limit(first=0,last=distance_m,intercept=.06-z,rate=-dz);
  equation
    t=min(limit.upper,max(limit.lower,-(x*dx+y*dy+z*dz)));
    e=x+t*dx;
    n=y+t*dy;
    h=z+t*dz;
    first=limit.lower;
    last=if noEvent(e*e+n*n+h*h>72.25) then -1 else limit.upper;
  end LampEnvelope;

  model LampIntegral "Finite Gaussian lobe with attenuation to the closest visible point"
    input Real x,y,z,dx,dy,dz,first,last,cx,cy,cz,rx,ry,rz,weight,side;
    output Real glow;
  protected
    Real a,b,c,u,v,w,variance,middle,sigma,e,n,h;
    SurfaceDetail.Ramp lo(value=(first-middle)/sigma,lower=-2,upper=2);
    SurfaceDetail.Ramp hi(value=(last-middle)/sigma,lower=-2,upper=2);
  equation
    a=(x-cx)/rx;
    b=(y-side*cy)/ry;
    c=(z-cz)/rz;
    u=dx/rx;
    v=dy/ry;
    w=dz/rz;
    variance=1/(u*u+v*v+w*w);
    middle=-(a*u+b*v+c*w)*variance;
    sigma=sqrt(variance);
    e=a+middle*u;
    n=b+middle*v;
    h=c+middle*w;
    glow=weight*2.507*sigma*(hi.fraction-lo.fraction)*exp(-.5*(e*e+n*n+h*h)-.105*min(last,max(first,middle)));
  end LampIntegral;

  model LampHullColor "Reduce exposure for cameras beside the lamp ports"
    input Real glow,frame;
    output Real red,green,blue;
  protected
    Real gain;
  equation
    gain=glow*(if noEvent(frame>=0) then .15 else 1);
    red=.49*gain;
    green=.235*gain;
    blue=.041*gain;
  end LampHullColor;

  model LampFrustum "Intersection with the near, far and four side planes of the projector"
    input Real x,y,z,dx,dy,dz,distance_m,slope,range_m;
    output Real first,last;
  protected
    Clip a(first=0,last=distance_m,intercept=-z,rate=-dz);
    Clip b(first=a.lower,last=a.upper,intercept=range_m+z,rate=dz);
    Clip c(first=b.lower,last=b.upper,intercept=-slope*z-x,rate=-slope*dz-dx);
    Clip d(first=c.lower,last=c.upper,intercept=-slope*z-y,rate=-slope*dz-dy);
    Clip e(first=d.lower,last=d.upper,intercept=-slope*z+x,rate=-slope*dz+dx);
    Clip f(first=e.lower,last=e.upper,intercept=-slope*z+y,rate=-slope*dz+dy);
  equation
    first=f.lower;
    last=f.upper;
  end LampFrustum;

  model LampQuadrature "Angle limits for inverse-square importance sampling"
    input Real x,y,z,dx,dy,dz,first,last;
    output Real closest,width,lo,hi;
  protected
    Real e,n,h;
  equation
    closest=-(x*dx+y*dy+z*dz);
    e=x+closest*dx;
    n=y+closest*dy;
    h=z+closest*dz;
    width=sqrt(.18+e*e+n*n+h*h);
    lo=atan2(first-closest,width);
    hi=atan2(last-closest,width);
  end LampQuadrature;

  model LampAbscissa "Midpoint of one angular integration bin"
    input Real closest,width,lo,hi,index,steps;
    output Real distance_m,weight;
  protected
    Real a;
  equation
    a=lo+(hi-lo)*(index+.5)/steps;
    distance_m=closest+width*sin(a)/cos(a);
    weight=(hi-lo)/(width*steps);
  end LampAbscissa;

  model LampAtlas "Clamp each projector footprint to its tile's outer texel centres"
    input Real x,y,z,w,slot;
    output Real u,v,depth;
  protected
    constant Real margin=.5/128;
  equation
    u=(slot+min(1-margin,max(margin,x/w*.5+.5)))/5;
    v=min(1-margin,max(margin,y/w*.5+.5));
    depth=z/w*.5+.5;
  end LampAtlas;

  model LampScatter "Spectral extinction and forward scattering by suspended particles"
    input Real x,y,z,dx,dy,dz,cosOuter,cosInner,range_m,power,receiver,blocker,path,weight,r,g,b;
    output Real red,green,blue;
  protected
    constant Real asymmetry=.55;
    Real distance_m,mu,base,phase,gain,length_m;
    SurfaceDetail.Ramp cone(value=-z/distance_m,lower=cosOuter,upper=cosInner);
    SurfaceDetail.Ramp falloff(value=distance_m,lower=.65*range_m,upper=range_m);
  equation
    distance_m=max(.07,sqrt(x*x+y*y+z*z));
    mu=min(1,max(-1,-(x*dx+y*dy+z*dz)/distance_m));
    base=1+asymmetry*asymmetry-2*asymmetry*mu;
    phase=(1-asymmetry*asymmetry)/(base*sqrt(base));
    gain=if noEvent(receiver-.00012<=blocker) then weight*power*cone.fraction*phase*(1-falloff.fraction) else 0;
    length_m=distance_m+path;
    red=r*gain*exp(-.29*length_m);
    green=g*gain*exp(-.16*length_m);
    blue=b*gain*exp(-.13*length_m);
  end LampScatter;

  model LampExposure "Signal-dependent sensor grain on the onboard camera"
    input Real x,y,frame,r,g,b;
    output Real red,green,blue;
  protected
    Real px,py,u,v,a,c,noise;
  equation
    px=x+frame*31;
    py=y+frame*71;
    u=.06711056*px+.00583715*py;
    v=.0923*py+.0173*px;
    a=52.9829189*(u-noEvent(floor(u)));
    c=43.121*(v-noEvent(floor(v)));
    noise=a-noEvent(floor(a))+c-noEvent(floor(c))-1;
    red=max(0,r+noise*sqrt(.000003+.0001*max(0,r)));
    green=max(0,g+noise*sqrt(.000003+.0001*max(0,g)));
    blue=max(0,b+noise*sqrt(.000003+.0001*max(0,b)));
  end LampExposure;
end SubmergedLamp;
