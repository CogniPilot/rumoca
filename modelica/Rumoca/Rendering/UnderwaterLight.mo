within Rumoca.Rendering;
package UnderwaterLight "Light transport shared by the raster and ray ocean views"
  model UnderwaterRay "Direction toward the sun after refraction at a locally horizontal surface"
    input Real sunE,sunN,sunUp,distance_m,samples;
    output Real east,north,up,interval;
  protected
    constant Real index=1.333;
  equation
    east=sunE/index;
    north=sunN/index;
    up=sqrt(1-(1-sunUp*sunUp)/(index*index));
    interval=if noEvent(samples>0 and sunUp>.05 and distance_m>0)
      then min(34,distance_m)/max(1,samples) else 0;
  end UnderwaterRay;

  model UnderwaterSample "Transmission through wave folds along a submerged viewing interval"
    input Real x,y,z,dx,dy,dz,tide,clock_s,east,north,up,interval,sampleIndex;
    output Real contribution;
  protected
    Real along,depth,travel,entryE,entryN,folds;
    SurfaceDetail.Ramp focus(value=1-abs(folds),lower=.69,upper=.98);
  equation
    along=(.5+sampleIndex)*interval;
    depth=tide-(z+along*dz);
    travel=max(0,depth)/max(.06,up);
    entryE=x+along*dx+east*travel;
    entryN=y+along*dy+north*travel;
    folds=sin(2.6*entryE+1.5*entryN+.72*clock_s)
      +.54*cos(-1.2*entryE+3.8*entryN-.48*clock_s)
      +.24*sin(4.1*entryE-1.6*entryN+.31*clock_s);
    contribution=if noEvent(depth>0)
      then focus.fraction*exp(-.145*max(0,depth)-.081*along)*interval else 0;
  end UnderwaterSample;

  model UnderwaterBeam "Forward scattering and sunlight tint at the camera"
    input Real dx,dy,dz,east,north,up,sunUp,light;
    output Real red,green,blue;
  protected
    SurfaceDetail.Ramp horizon(value=sunUp,lower=.05,upper=.43);
    Real forward,gain;
  equation
    forward=max(0,dx*east+dy*north+dz*up)^4;
    gain=light*(.010+.048*forward)*horizon.fraction;
    red=.11*gain;
    green=.31*gain;
    blue=.37*gain;
  end UnderwaterBeam;

  model UnderwaterFill "Wind attenuation, moonlight and twilight fill for submerged surfaces"
    input Real sunUp,wind,moonlight;
    output Real illumination;
  protected
    SurfaceDetail.Ramp day(value=sunUp,lower=-.10,upper=.08);
  equation
    illumination=(.15+.85*day.fraction)*exp(-.045*wind)*((.3+.7*moonlight)*(1-day.fraction)+day.fraction);
  end UnderwaterFill;
  annotation(Documentation(info="<html>
<p>For a locally level surface, <code>UnderwaterRay</code> divides the east and north solar
components by 1.333. A sun directly overhead therefore has no horizontal deflection.</p>
</html>"));
end UnderwaterLight;
