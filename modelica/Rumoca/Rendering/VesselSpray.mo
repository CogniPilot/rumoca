within Rumoca.Rendering;
package VesselSpray "Finite camera exposure of hull spray and water-entry streaks"
  constant Real lifetime=2 "Latest possible exposure after birth, in seconds";

  model SprayBatch "Skip drawing an empty or fully expired instance buffer"
    input Real now,lastBirth,instances;
    output Real visible;
  equation
    visible=if noEvent(instances>0 and now-lastBirth<lifetime) then 1 else 0;
  end SprayBatch;

  model SprayPath "Ballistic exposure endpoints clipped at the water surface"
    input Real originE,originN,originU,birth,launchE,launchN,launchU,radius,level,exposure,clock_s,bow;
    output Real east,north,up,baseE,baseN,baseU,velocityU,age,visible;
  protected
    Real t,tip,base,waterGate,active;
  equation
    age=clock_s-birth;
    t=max(0,age-exposure);
    east=originE+age*launchE;
    north=originN+age*launchN;
    tip=originU+age*(launchU-4.905*age);
    base=originU+t*(launchU-4.905*t);
    baseE=originE+t*launchE;
    baseN=originN+t*launchN;
    baseU=max(level,base);
    up=max(level,tip);
    velocityU=launchU-9.81*age;
    active=if noEvent(radius>0 and age>=0 and age<=lifetime) then 1 else 0;
    waterGate=if noEvent(bow>0) then tip-level else max(tip,base)-level+.015;
    visible=if noEvent(waterGate>=0) then active else 0;
  end SprayPath;

  model SprayMist "Expand suspended mist while stretching drops along the projected velocity"
    input Real x,y,speedX,speedY,depth,pixels,scale,age,size_m;
    output Real deltaX,deltaY,opacity,mist;
  protected
    SurfaceDetail.Ramp fog(value=size_m,lower=.01,upper=.023);
    Real pixel,radius,sx,sy,duration,inverse,stretch,ax,ay,width,length_m;
  equation
    mist=fog.fraction;
    pixel=max(.0001,-depth/(pixels*scale));
    radius=max(size_m*(1+mist*age*1.8),pixel*.72);
    duration=min(age,.004);
    sx=speedX*duration;
    sy=speedY*duration;
    inverse=1/max(1e-12,sqrt((sx+.000001)^2+sy^2));
    ax=(sx+.000001)*inverse;
    ay=sy*inverse;
    stretch=radius+.5*sqrt(sx*sx+sy*sy);
    width=radius*x;
    length_m=stretch*(2*y-1);
    deltaX=ax*length_m-ay*width;
    deltaY=ay*length_m+ax*width;
    opacity=(.96-.52*mist)*min(1,size_m/radius)*sqrt(radius/stretch)*exp(-1.21*age);
  end SprayMist;

  model SprayRim "Forward scattering from a droplet lit by low sunlight"
    input Real tipE,tipN,tipU,eyeE,eyeN,eyeU,sunE,sunN,sunU,storm;
    output Real red,green,blue;
  protected
    SurfaceDetail.Ramp day(value=sunU,lower=-.12,upper=.22);
    SurfaceDetail.Ramp high(value=sunU,lower=0,upper=.36);
    Real x,y,z,rim,light,gain;
  equation
    x=tipE-eyeE;
    y=tipN-eyeN;
    z=tipU-eyeU;
    rim=max(0,(x*sunE+y*sunN+z*sunU)/max(.00001,sqrt(x*x+y*y+z*z)))^5;
    light=day.fraction*(1-.56*storm);
    gain=light*(1+.62*rim);
    red=.054*(1-light)+gain*(1+.26*high.fraction);
    green=.094*(1-light)+gain*(.58+.63*high.fraction);
    blue=.15*(1-light)+gain*(.32+.79*high.fraction);
  end SprayRim;

  model SprayStreak "Resolved water-entry ribbon in camera coordinates"
    input Real x,y,ax,ay,az,bx,by,bz,pixels,scale,size_m;
    output Real right,up,depth,opacity;
  protected
    Real dx,dy,inverse,radius,pixel;
  equation
    dx=bx-ax+.000001;
    dy=by-ay+.000001;
    inverse=1/max(1e-12,sqrt(dx*dx+dy*dy));
    pixel=max(.0001,-bz/(pixels*scale));
    radius=max(size_m,pixel*.72);
    right=(1-y)*ax+y*bx+radius*inverse*(-x*dy+dx*(2*y-1));
    up=(1-y)*ay+y*by+radius*inverse*(x*dx+dy*(2*y-1));
    depth=(1-y)*az+y*bz;
    opacity=.74*min(1,size_m/radius);
  end SprayStreak;

  model SprayRadius "Unit radius of a moving parcel"
    input Real x,y;
    output Real radius;
  equation
    radius=sqrt(x*x+(2*y-1)^2);
  end SprayRadius;

  model SprayGrain "Advect filtered grain with the parcel to avoid screen-space crawling"
    input Real x,y,alpha,speedE,speedN,mist,radius,pixel;
    output Real opacity;
  protected
    SurfaceDetail.Ramp edge(value=radius,lower=0,upper=1);
    SurfaceDetail.Ramp blur(value=pixel,lower=.14,upper=.60);
    Real a,b,seed,k,grain;
  equation
    a=noEvent(floor(7*x+12*speedE));
    b=noEvent(floor(14*y+12*speedN));
    seed=.06711056*a+.00583715*b;
    k=52.9829189*(seed-noEvent(floor(seed)));
    grain=k-noEvent(floor(k));
    opacity=alpha*(1-edge.fraction)*(1+(-.74+1.48*grain)*mist*(1-blur.fraction));
  end SprayGrain;

  model SprayTaper "Feather the sides and ends of a water-entry streak"
    input Real x,y,alpha;
    output Real opacity;
  protected
    SurfaceDetail.Ramp edge(value=abs(x),lower=.08,upper=.56+.44*y);
    SurfaceDetail.Ramp startFade(value=y,lower=0,upper=.12);
    SurfaceDetail.Ramp endFade(value=y,lower=.86,upper=1);
  equation
    opacity=alpha*(1-edge.fraction)*startFade.fraction*(1-endFade.fraction);
  end SprayTaper;

  model SprayTint "Translucent blue edge and bright core of a spray streak"
    input Real x,alpha,lightR,lightG,lightB;
    output Real red,green,blue,opacity;
  equation
    red=(.92-.38*abs(x))*lightR;
    green=(.97-.25*abs(x))*lightG;
    blue=(1-.23*abs(x))*lightB;
    opacity=if noEvent(alpha<.008) then 0 else alpha;
  end SprayTint;

  model ParcelVertex "A corner of the exposed parcel, in the camera frame"
    input Real x,y,originE,originN,originU,birth,launchE,launchN,launchU,radius,level,exposure;
    input Real clock_s,bow,pixels,scale,eyeE,eyeN,eyeU,sunE,sunN,sunU,storm;
    input Real ex,ey,ez,nx,ny,nz,ux,uy,uz,tx,ty,tz "World-to-view matrix columns";
    output Real right,up,depth,visible,alpha,red,green,blue,mist;
  protected
    SprayPath path(originE=originE,originN=originN,originU=originU,birth=birth,
      launchE=launchE,launchN=launchN,launchU=launchU,radius=radius,
      level=level,exposure=exposure,clock_s=clock_s,bow=bow);
    Real px,py,pz;
    SprayMist drop(x=x,y=y,speedX=ex*launchE+nx*launchN+ux*path.velocityU,
      speedY=ey*launchE+ny*launchN+uy*path.velocityU,depth=pz,pixels=pixels,
      scale=scale,age=path.age,size_m=radius);
    SprayRim light(tipE=path.east,tipN=path.north,tipU=path.up,eyeE=eyeE,eyeN=eyeN,
      eyeU=eyeU,sunE=sunE,sunN=sunN,sunU=sunU,storm=storm);
    SprayStreak ribbon(x=x,y=y,ax=ex*path.baseE+nx*path.baseN+ux*path.baseU+tx,
      ay=ey*path.baseE+ny*path.baseN+uy*path.baseU+ty,
      az=ez*path.baseE+nz*path.baseN+uz*path.baseU+tz,
      bx=px,by=py,bz=pz,pixels=pixels,scale=scale,size_m=radius);
  equation
    px=ex*path.east+nx*path.north+ux*path.up+tx;
    py=ey*path.east+ny*path.north+uy*path.up+ty;
    pz=ez*path.east+nz*path.north+uz*path.up+tz;
    visible=path.visible;
    right=if noEvent(bow>0) then px+drop.deltaX else ribbon.right;
    up=if noEvent(bow>0) then py+drop.deltaY else ribbon.up;
    depth=if noEvent(bow>0) then pz else ribbon.depth;
    alpha=if noEvent(bow>0) then drop.opacity else ribbon.opacity;
    mist=if noEvent(bow>0) then drop.mist else 0;
    red=if noEvent(bow>0) then light.red else 1;
    green=if noEvent(bow>0) then light.green else 1;
    blue=if noEvent(bow>0) then light.blue else 1;
  end ParcelVertex;

  model ParcelPixel "Filtered droplet or ribbon coverage and linear radiance"
    input Real x,y,alpha,speedE,speedN,mist,lightR,lightG,lightB,radius,pixel,bow;
    output Real red,green,blue,opacity;
  protected
    SprayGrain grain(x=x,y=y,alpha=alpha,speedE=speedE,speedN=speedN,
      mist=mist,radius=radius,pixel=pixel);
    SprayTaper taper(x=x,y=y,alpha=alpha);
    SprayTint tint(x=x,alpha=if noEvent(bow>0) then grain.opacity else taper.opacity,
      lightR=lightR,lightG=lightG,lightB=lightB);
  equation
    red=tint.red;
    green=tint.green;
    blue=tint.blue;
    opacity=tint.opacity;
  end ParcelPixel;

  annotation(Documentation(info="<html><p>Both the bow mist and the longer water-entry streaks use a timestamped release from <a href=\"modelica://Rumoca.Rendering.SprayRelease\">SprayRelease</a>. <code>ParcelVertex</code> clips the flight at the sampled water level and projects the finite exposure into camera coordinates.</p><p>The host interpolates speed, tint and mist across the parcel. <code>ParcelPixel</code> uses the pixel footprint of the radius to suppress grain at a distance.</p></html>"));
end VesselSpray;
