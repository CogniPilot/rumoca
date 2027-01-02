within Rumoca.Rendering;
package RayCaustics "Recover the local refracted solar ray bundle that illuminates a submerged point"
  model CausticReceiver "Exclude dry, deep and unlit receivers before sampling the wave field"
    input Real tide,receiverUp,sunUp;
    output Real depth,spacing,active;
  equation
    depth=tide-receiverUp;
    spacing=.12;
    active=if noEvent(sunUp>.05 and depth>0 and depth<=16) then 1 else 0;
  end CausticReceiver;

  model CausticEntry "Transport the refracted ray from a wave sample onto the receiver plane"
    input Real east,north,tide,height,slopeE,slopeN,sunE,sunN,sunUp,receiverUp;
    output Real landingE,landingN,power,entryUp;
  protected
    OceanCausticRay ray(sunEast=sunE,sunNorth=sunN,sunUp=sunUp,
      slopeEast=slopeE,slopeNorth=slopeN,depth=entryUp-receiverUp);
  equation
    entryUp=tide+height;
    landingE=east+ray.east;
    landingN=north+ray.north;
    power=ray.incidence;
  end CausticEntry;

  model CausticSeed "Initial estimate from the displacement directly above the receiver"
    input Real targetE,targetN,landingE,landingN;
    output Real east,north;
  equation
    east=targetE+(targetE-landingE);
    north=targetN+(targetN-landingN);
  end CausticSeed;

  model CausticCorrection "Bounded Newton step using the two neighbouring refracted rays"
    input Real targetE,targetN,centerE,centerN,eastE,eastN,northE,northN,spacing;
    output Real deltaE,deltaN,area,converged;
  protected
    Real a,b,c,d,e,n,denominator,x,y,scale;
  equation
    a=(eastE-centerE)/spacing;
    b=(eastN-centerN)/spacing;
    c=(northE-centerE)/spacing;
    d=(northN-centerN)/spacing;
    area=a*d-b*c;
    e=targetE-centerE;
    n=targetN-centerN;
    converged=if noEvent(e*e+n*n<.015*.015 or abs(area)<.001) then 1 else 0;
    denominator=if noEvent(abs(area)<.001) then 1 else area;
    x=(d*e-c*n)/denominator;
    y=(a*n-b*e)/denominator;
    scale=min(1,.8/max(.0001,sqrt(x*x+y*y)));
    deltaE=x*scale;
    deltaN=y*scale;
  end CausticCorrection;

  model CausticPath "Direction and distance of the submerged segment for the occlusion query"
    input Real x,y,z,targetE,targetN,targetUp;
    output Real lightE,lightN,lightUp,distance_m;
  protected
    Real e,n,h,scale;
  equation
    e=x-targetE;
    n=y-targetN;
    h=z-targetUp;
    distance_m=sqrt(e*e+n*n+h*h);
    scale=1/max(.001,distance_m);
    lightE=e*scale;
    lightN=n*scale;
    lightUp=h*scale;
  end CausticPath;

  model CausticFocus "Finite sample footprint limits concentration at a fold in the ray map"
    input Real lightE,lightN,lightUp,path,normalE,normalN,normalUp,landingE,landingN,targetE,targetN,depth,power,area;
    output Real irradiance;
  protected
    Real e,n,facing,incident;
    SurfaceDetail.Ramp error(value=sqrt(e*e+n*n),lower=.04,upper=.22);
    SurfaceDetail.Ramp deep(value=depth,lower=9,upper=16);
  equation
    e=landingE-targetE;
    n=landingN-targetN;
    facing=max(0,normalE*lightE+normalN*lightN+normalUp*lightUp);
    incident=power*facing*(1-error.fraction);
    irradiance=if noEvent(incident>.0001 and lightUp>0)
      then incident*exp(-.18*path)*(1-deep.fraction)/max(.20,abs(area)) else 0;
  end CausticFocus;
  annotation(Documentation(info="<html>
<p><code>CausticReceiver</code> tests depth before sampling waves. It enables the light
calculation for a submerged point at most 16 m below the surface when the upward solar
component exceeds 0.05.</p>
</html>"));
end RayCaustics;
