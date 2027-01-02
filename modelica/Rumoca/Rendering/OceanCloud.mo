within Rumoca.Rendering;
package OceanCloud "Ocean star field and hemispherical cloud transport"
  model CloudMotion "Reuse the cloud atlas until advection crosses a two metre cell"
    input Real drift(unit="m");
    output Real offset_m(unit="m");
  equation
    offset_m = noEvent(2*floor(drift/2 + 0.5));
  end CloudMotion;

  model VaporLookup "Cubic interpolation between periodic noise texel centres"
    input Real x, y, z, width, height, depth;
    output Real u, v, w;
  protected
    Real i, j, k, dx, dy, dz;
  equation
    i = noEvent(floor(x));
    j = noEvent(floor(y));
    k = noEvent(floor(z));
    dx = x-i;
    dy = y-j;
    dz = z-k;
    u = (i + dx*dx*(3-2*dx) + 0.5)/width;
    v = (j + dy*dy*(3-2*dy) + 0.5)/height;
    w = (k + dz*dz*(3-2*dz) + 0.5)/depth;
  end VaporLookup;

  model SkyLookup "Star cell and cloud-map address of a unit ENU ray"
    input Real east, north, up, solarUp, detail;
    output Real cellX, cellY, cellZ, brightness, u, v, sampleCloud;
  protected
    Real angle, x, y, dx, dy, edge, horizon, light;
  equation
    angle = atan2(north,east);
    x = angle*0.15915494*680;
    y = up*280;
    cellX = noEvent(floor(x));
    cellY = noEvent(floor(y));
    cellZ = 39;
    dx = x-cellX-0.5;
    dy = y-cellY-0.5;
    edge = max(0,min(1,(sqrt(dx*dx+dy*dy)-0.07)/0.10));
    horizon = max(0,min(1,(up-0.12)/0.24));
    light = max(0,min(1,(solarUp+0.12)/0.21));
    brightness = 0.19*(1-edge*edge*(3-2*edge))*horizon*horizon*(3-2*horizon)*(1-light*light*(3-2*light));
    u = angle/6.2831853 + 0.5;
    v = asin(max(-1,min(1,up)))/1.5707963;
    sampleCloud = noEvent(if up < 0.018 or detail <= 0 then 0 else 1);
  end SkyLookup;

  model SkyComposite "Cloud scattering and transmittance over the solar, lunar and stellar background"
    input Real clearR, clearG, clearB, noise, brightness, cloudR, cloudG, cloudB, transmission;
    output Real red, green, blue;
  protected
    Real star;
  equation
    star = noEvent(if noise > 0.996 then brightness else 0);
    red = cloudR + transmission*(clearR + 0.67*star);
    green = cloudG + transmission*(clearG + 0.78*star);
    blue = cloudB + transmission*(clearB + 0.97*star);
  end SkyComposite;

  model CloudDirection "Hemispherical texel direction, quadrature count and jitter coordinates"
    input Real u, v, detail;
    output Real east, north, up, steps, noiseX, noiseY, noiseZ;
  protected
    Real angle, altitude;
  equation
    angle = (u-0.5)*6.2831853;
    altitude = v*1.5707963;
    east = cos(angle)*cos(altitude);
    north = sin(angle)*cos(altitude);
    up = sin(altitude);
    steps = noEvent(if up < 0.018 or detail <= 0 then 0 else if detail >= 2 then 14 else 7);
    noiseX = east*106;
    noiseY = north*106;
    noiseZ = up*106;
  end CloudDirection;

  model CloudInterval "Intersection with a curved layer and lighting common to the whole path"
    input Real east, north, up, sunE, sunN, sunU, steps, noise;
    output Real mu, base, top, lower, spacing, offset, daylight, forward, dusk, visibility;
  protected
    Real upper, solar, horizon, twilight;
  equation
    mu = 260*up;
    base = 521;
    top = 1.42*521.42;
    lower = base/(sqrt(mu*mu+base)+mu);
    upper = top/(sqrt(mu*mu+top)+mu);
    spacing = (upper-lower)/max(1,steps);
    offset = 0.15+0.70*noise;
    solar = min(1,max(0,(sunU+0.12)/0.21));
    daylight = solar*solar*(3-2*solar);
    forward = max(0,east*sunE+north*sunN+up*sunU)^11;
    twilight = min(1,max(0,(abs(sunU)-0.03)/0.45));
    dusk = (1-twilight*twilight*(3-2*twilight))*daylight;
    horizon = min(1,max(0,(up-0.018)/0.076));
    visibility = exp(-0.095*lower)*horizon*horizon*(3-2*horizon);
  end CloudInterval;

  model CloudSample "Advected quadrature point and its probe toward the sun"
    input Real east, north, sunE, sunN, sunU, driftE, driftN;
    input Real mu, base, top, lower, spacing, offset, index;
    output Real x, y, z, height, shadeX, shadeY, shadeZ, shadeHeight;
  protected
    Real path;
    FairProbe shade(x=x,y=y,z=z,height=height,sunE=sunE,sunN=sunN,sunU=sunU,index=0);
  equation
    path = lower+(index+offset)*spacing;
    height = min(1,max(0,(path*(2*mu+path)-base)/(top-base)));
    x = east*path - 0.001*driftE;
    y = north*path - 0.001*driftN;
    z = 4.15 + 0.36*height;
    shadeX = shade.px;
    shadeY = shade.py;
    shadeZ = shade.pz;
    shadeHeight = shade.h;
  end CloudSample;

  model CloudOctaves "Tilted vapour cells at three spatial scales"
    input Real x, y, z, height;
    output Real aX, aY, aZ, bX, bY, bZ, cX, cY, cZ;
  equation
    aX = 1.52*x+0.35*height;
    aY = 1.52*y-0.24*height;
    aZ = 2.85*z;
    bX = 2.08*aX+13.2;
    bY = 2.08*aY+13.2;
    bZ = 2.08*aZ+13.2;
    cX = 4.14*aZ-9.4;
    cY = 4.14*aX-9.4;
    cZ = 4.14*aY-9.4;
  end CloudOctaves;

  model CloudDensity "Moisture threshold and extinction support"
    input Real coarse, medium, fine, height, storm;
    output Real density, occupied;
  protected
    Real moisture, base, edge, fraction;
  equation
    moisture = 0.54*coarse + 0.28*medium + 0.18*fine;
    base = min(1,max(0,height/0.16));
    edge = 0.627+0.21*height*height+0.13*(1-base*base*(3-2*base))-0.14*storm;
    fraction = min(1,max(0,(moisture-edge+0.047)/0.111));
    density = fraction*fraction*(3-2*fraction);
    occupied = noEvent(if density < 0.002 then 0 else 1);
  end CloudDensity;

  model CloudTransfer "One front-to-back sunlight and moonlight transport step"
    input Real priorR, priorG, priorB, priorTransmission;
    input Real height, density, shade, daylight, forward, dusk, moonlight, storm, spacing;
    output Real red, green, blue, transmission, opaque;
  protected
    Real glow, sunlight, ambient, night, litR, litG, litB, opacity, weight;
  equation
    glow = exp(-1.55*shade-0.32*density);
    sunlight = glow*(1+0.65*forward);
    ambient = (0.23+0.77*daylight)*daylight;
    night = (0.8+0.7*glow)*(0.13+0.87*moonlight)*(1-daylight);
    litR = 0.085*night+(0.31+0.44*height+0.56*sunlight)*ambient;
    litG = 0.117*night+(0.37+0.43*height+0.55*sunlight)*ambient;
    litB = 0.17*night+(0.48+0.40*height+0.51*sunlight)*ambient;
    opacity = 1-exp(-density*spacing*18);
    weight = priorTransmission*opacity*(1-0.44*storm);
    red = priorR+weight*litR*(1+0.05*dusk);
    green = priorG+weight*litG*(1-0.23*dusk);
    blue = priorB+weight*litB*(1-0.37*dusk);
    transmission = priorTransmission*(1-opacity);
    opaque = noEvent(if transmission < 0.009 then 1 else 0);
  end CloudTransfer;

  model CloudResolve "Distant cloud fade toward an unobstructed horizon"
    input Real lightR, lightG, lightB, through, visibility;
    output Real red, green, blue, transmission;
  equation
    red = visibility*lightR;
    green = visibility*lightG;
    blue = visibility*lightB;
    transmission = (1-visibility)+through*visibility;
  end CloudResolve;

  model IceLayer "Advection of elongated ice crystals above cumulus"
    input Real east,north,up,travelE,travelN;
    output Real x,y,warpX,warpY;
  protected
    Real e,n;
  equation
    e=east/max(0.075,up+0.075)-0.00034*travelE;
    n=north/max(0.075,up+0.075)-0.00034*travelN;
    x=0.81*e-0.58*n;
    y=0.58*e+0.81*n;
    warpX=x*2.3;
    warpY=y*2.3;
  end IceLayer;

  model IceSample "Detail coordinates of the upper cloud layer"
    input Real x,y,noise;
    output Real u,v,s,t;
  protected
    Real offset;
  equation
    offset=y+0.12*noise+0.08*sin(x*2);
    u=x*1.6;
    v=offset*8;
    s=x*0.76;
    t=offset*0.76;
  end IceSample;

  model IceScatter "Light from the high cloud veil"
    input Real east,north,up,travelE,travelN,forward,r,g,b,vaporR,vaporG,vaporB;
    output Real red,green,blue;
  protected
    IceLayer layer(east=east,north=north,up=up,travelE=travelE,travelN=travelN);
    SurfaceDetail.TextureNoise warp(x=layer.warpX,y=layer.warpY);
    IceSample site(x=layer.x,y=layer.y,noise=warp.amplitude);
    SurfaceDetail.TextureCloud coarse(x=site.u,y=site.v);
    SurfaceDetail.TextureCloud fine(x=site.s,y=site.t);
    SurfaceDetail.Ramp veil(value=0.62*coarse.amplitude+0.38*fine.amplitude,lower=0.48,upper=0.78);
    SurfaceDetail.Ramp horizon(value=up,lower=0.025,upper=0.28);
    Real alpha,scatter;
  equation
    alpha=0.38*veil.fraction*horizon.fraction;
    scatter=alpha*(0.83+forward);
    red=r*(1-alpha)+vaporR*scatter;
    green=g*(1-alpha)+vaporG*scatter;
    blue=b*(1-alpha)+vaporB*scatter;
  end IceScatter;

  model CloudEdge "Extra texture sampling only near an exposed cloud boundary"
    input Real coarse,medium,fine,height,bands;
    output Real excess,refine,neutral;
  protected
    SurfaceDetail.Ramp base(value=height,lower=0,upper=0.16);
  equation
    excess=0.54*coarse+0.28*medium+0.18*fine-(0.627+0.21*height*height+0.13*(1-base.fraction));
    refine=noEvent(if abs(excess)<0.16 then bands else 0);
    neutral=0.5;
  end CloudEdge;

  model DropletSite "Fine texture coordinates relative to the broad vapour cells"
    input Real x,y,z,index;
    output Real px,py,pz;
  protected
    Real scale;
  equation
    scale=noEvent(if index<1 then 8.9 elseif index<2 then 18.4 else 37.2);
    px=scale*x;
    py=scale*y;
    pz=scale*z;
  end DropletSite;

  model CloudDetail "Small droplets visible at the selected resolution"
    input Real excess,first,second,third;
    output Real density,occupied;
  protected
    SurfaceDetail.Ramp layer(value=excess+0.078*(first-0.5)+0.045*(second-0.5)+0.024*(third-0.5),
      lower=-0.047,upper=0.064);
  equation
    density=layer.fraction;
    occupied=noEvent(if density<0.002 then 0 else 1);
  end CloudDetail;

  model FairProbe "Successive samples of cloud cover toward the sun"
    input Real x,y,z,height,sunE,sunN,sunU,index;
    output Real px,py,pz,h;
  protected
    Real distance,rise;
  equation
    distance=noEvent(if index<1 then 0.055 elseif index<2 then 0.142 else 0.264);
    rise=noEvent(if index<1 then 0.131 elseif index<2 then 0.338 else 0.629);
    px=x+distance*sunE;
    py=y+distance*sunN;
    pz=z+distance*sunU;
    h=height+rise*sunU;
  end FairProbe;

  model FairScatter "Front-to-back light transport through fair weather cumulus"
    input Real priorR,priorG,priorB,through,vaporR,vaporG,vaporB;
    input Real height,density,first,second,third,forward,spacing;
    output Real red,green,blue,transmission,opaque;
  protected
    Real sunlight,phase,opacity;
  equation
    sunlight=exp(-1.55*(first+0.76*second+0.48*third)-0.32*density);
    phase=sunlight*(1+1.4*forward);
    opacity=1-exp(-density*spacing*18);
    red=priorR+through*opacity*(0.225+height*0.49+1.21*phase)*vaporR;
    green=priorG+through*opacity*(0.296+height*0.48+1.16*phase)*vaporG;
    blue=priorB+through*opacity*(0.412+height*0.40+1.08*phase)*vaporB;
    transmission=through*(1-opacity);
    opaque=noEvent(if transmission<0.009 then 1 else 0);
  end FairScatter;

  model FairComposite "Blend the sky and the transmitted light near the horizon"
    input Real r,g,b,lightR,lightG,lightB,through,visibility;
    output Real red,green,blue,transmission;
  protected
    CloudResolve resolve(lightR=lightR,lightG=lightG,lightB=lightB,through=through,visibility=visibility);
  equation
    transmission=resolve.transmission;
    red=resolve.red+transmission*r;
    green=resolve.green+transmission*g;
    blue=resolve.blue+transmission*b;
  end FairComposite;
  annotation(Documentation(info="<html>
<p><code>CloudMotion</code> rounds drift in metres to a two-metre atlas offset. For example,
0.9 m maps to zero and 1.1 m to 2 m. Compare the residual drift when checking continuity
across a cell boundary.</p>
</html>"));
end OceanCloud;
