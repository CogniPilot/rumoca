within Rumoca.Rendering;
package OceanDome "Shared radiance atlas for the sky, reflections and Snell's window"
  model AtlasRefresh "Reuse a sky capture only while it represents the current weather"
    input Real now_s,previous_s,storm,unchanged;
    output Real reuse,width,height;
  protected
    Real lifetime_s;
  equation
    lifetime_s=noEvent(if storm>0.3 then 0.075 else 0.35);
    reuse=noEvent(if unchanged>0 and now_s>=previous_s and now_s-previous_s<lifetime_s then 1 else 0);
    width=512;
    height=192;
    annotation(Documentation(info="<html><p>The initial sky atlas is refreshed on a lighting change or a rewind. During a storm the shorter interval keeps the light reflected in the water in step with the flashes in the sky.</p></html>"));
  end AtlasRefresh;

  model ReflectionCapture "Placed Earth reflections use half the atlas resolution on each axis"
    input Real now_s,previous_s,storm,unchanged;
    output Real reuse,width,height;
  protected
    AtlasRefresh atlas(now_s=now_s,previous_s=previous_s,storm=storm,unchanged=unchanged);
  equation
    reuse=atlas.reuse;
    width=atlas.width/2;
    height=atlas.height/2;
  end ReflectionCapture;

  model Hundredth "Nearest hundredth, with ties rounded away from zero"
    input Real value;
    output Real index;
  equation
    index=noEvent(if value<0 then -floor(-100*value+0.5) else floor(100*value+0.5));
  end Hundredth;

  model ReflectionKey "Lighting and weather inputs that invalidate a placed Earth reflection"
    input Real sunE,sunN,sunU,low,middle,high,storm,rangeM;
    output Real east,north,up,lowCover,middleCover,highCover,strength,visibility;
  protected
    Hundredth e(value=sunE),n(value=sunN),u(value=sunU),cover(value=low),rain(value=storm);
  equation
    east=e.index;
    north=n.index;
    up=u.index;
    lowCover=cover.index;
    middleCover=middle;
    highCover=high;
    strength=rain.index;
    visibility=rangeM;
  end ReflectionKey;

  model DomeAddress "The map extends nine hundredths of a radian below the horizon"
    input Real east,north,up;
    output Real u,v;
  equation
    u=atan2(north,east)/6.2831853+.5;
    v=(asin(min(1,max(-1,up)))+.09)/1.66079633;
  end DomeAddress;

  model DomeDirection
    input Real u,v;
    output Real east,north,up;
  protected
    Real azimuth,elevation;
  equation
    azimuth=(u-.5)*6.2831853;
    elevation=v*1.66079633-.09;
    east=cos(azimuth)*cos(elevation);
    north=sin(azimuth)*cos(elevation);
    up=sin(elevation);
  end DomeDirection;

  model DomeSun "Filter the visible solar disc over a pixel footprint"
    input Real up,separation,footprint,r,g,b,through;
    output Real red,green,blue,transmission;
  protected
    Real edge,disc;
    SurfaceDetail.Ramp limb(value=separation,lower=.00465-edge,upper=.00465+edge);
  equation
    edge=max(.00005,.5*footprint);
    disc=if noEvent(up>=0) then (1-limb.fraction)*through else 0;
    red=r+5*disc;
    green=g+3.6*disc;
    blue=b+2.1*disc;
    transmission=through;
  end DomeSun;

  model DomeStars "Attenuate the star field by the same cloud layer as the sun"
    input Real r,g,b,through,starR,starG,starB;
    output Real red,green,blue,alpha;
  equation
    red=r+through*starR;
    green=g+through*starG;
    blue=b+through*starB;
    alpha=1;
  end DomeStars;

  model DomeLookup "Radiance lookup and angular distance to the sun before pixel filtering"
    input Real east,north,up,sunE,sunN,sunU;
    output Real u,v,separation;
  protected
    DomeAddress address(east=east,north=north,up=up);
  equation
    u=address.u;
    v=address.v;
    separation=sqrt((east-sunE)^2+(north-sunN)^2+(up-sunU)^2);
  end DomeLookup;

  model AtlasRay "Resolve the sky and choose the optical path for one atlas texel"
    input Real u,v,sunE,sunN,sunU,moonE,moonN,moonU,travelE,travelN,storm,detail;
    output Real east,north,up,red,green,blue,through,vaporR,vaporG,vaporB,cumulus,steps;
    output Real sunCosine,moonCosine,moonlight,day,dusk,ambient;
    output Real bands,ice,mu,base,top,lower,spacing,offset,forward,visibility;
  protected
    DomeDirection ray(u=u,v=v);
    Real moonNorm;
    EarthSky sky(rayUp=up,sunUp=sunU,sunCosine=sunCosine,moonCosine=moonCosine,moonlit=moonlight);
    SurfaceDetail.TextureCloud pattern(x=east/max(.045,up)*1.45-travelE*.001,
      y=north/max(.045,up)*1.45-travelN*.001);
    SurfaceDetail.TextureNoise grain(x=east*430,y=north*430);
    DomeCloud cloud(up=up,sunUp=sunU,moonUp=moonU,phase=moonlight,cosine=moonCosine,
      day=sky.day,storm=storm,pattern=pattern.amplitude,grain=grain.amplitude,
      r=sky.red,g=sky.green,b=sky.blue,detail=detail);
    OceanCloud.CloudInterval beam(east=east,north=north,up=up,sunE=sunE,sunN=sunN,sunU=sunU,
      steps=steps,noise=0.5);
    Real cover;
  equation
    east=ray.east;
    north=ray.north;
    up=ray.up;
    sunCosine=east*sunE+north*sunN+up*sunU;
    moonlight=sqrt(moonE^2+moonN^2+moonU^2);
    moonNorm=sqrt(moonE^2+moonN^2+(moonU+1e-10)^2);
    moonCosine=(east*moonE+north*moonN+up*(moonU+1e-10))/max(1e-15,moonNorm);
    day=sky.day;
    dusk=cloud.dusk;
    ambient=cloud.ambient;
    vaporR=cloud.vaporR;
    vaporG=cloud.vaporG;
    vaporB=cloud.vaporB;
    cumulus=noEvent(if cloud.mode>0.5 and cloud.mode<1.5 then 1 else 0);
    steps=noEvent(if cloud.mode>1.5 then 12 elseif cumulus<0.5 or up<0.018 then 0
      elseif detail<1.5 then 6 elseif detail<2.5 then 14 else 32);
    bands=noEvent(if cumulus<0.5 or steps<1 then 0 elseif detail>2.5 then 3 elseif detail>1.5 then 2 else 1);
    ice=noEvent(if bands>1 then 1 else 0);
    mu=beam.mu;
    base=beam.base;
    top=beam.top;
    lower=beam.lower;
    spacing=beam.spacing;
    offset=beam.offset;
    forward=beam.forward;
    visibility=beam.visibility;
    cover=(1-cumulus)*cloud.cover;
    through=1-cover;
    red=through*cloud.clearR+cover*vaporR;
    green=through*cloud.clearG+cover*vaporG;
    blue=through*cloud.clearB+cover*vaporB;
    annotation(Documentation(info="<html><p>The sky, reflections and light transmitted through the water share one radiance atlas. Each texel supplies the background and transmittance. Fair cumulus uses the sampled vapour field in place of thin cover. Storms integrate the curved cloud layer over thin cover.</p></html>"));
  end AtlasRay;

  model DomeCloud "Thin fair-weather cover and the lunar disc"
    input Real up,sunUp,moonUp,phase,cosine,day,storm,pattern,grain,r,g,b,detail;
    output Real clearR,clearG,clearB,vaporR,vaporG,vaporB,dusk,ambient,cover,mode;
  protected
    SurfaceDetail.Ramp sunset(value=abs(sunUp),lower=.03,upper=.48);
    SurfaceDetail.Ramp lunar(value=cosine,lower=.999975,upper=.999998);
    SurfaceDetail.Ramp moonrise(value=moonUp,lower=0,upper=.025);
    SurfaceDetail.Ramp patch(value=pattern,lower=.51-.14*storm,upper=.72-.18*storm);
    SurfaceDetail.Ramp horizon(value=up,lower=.025,upper=.22);
    Real moon;
  equation
    dusk=1-sunset.fraction;
    ambient=.13+.87*max(day,phase);
    moon=phase*lunar.fraction*moonrise.fraction*(.65+.35*grain);
    clearR=r+.72*moon;
    clearG=g+.81*moon;
    clearB=b+moon;
    vaporR=ambient*((1-day)*.028+day*(.87+.13*dusk));
    vaporG=ambient*((1-day)*.04+day*(.91-.20*dusk));
    vaporB=ambient*((1-day)*.065+day*(.92-.44*dusk));
    cover=.81*patch.fraction*horizon.fraction;
    mode=noEvent(if storm>=.001 then 2 elseif detail>=.5 then 1 else 0);
  end DomeCloud;

  model StormLayer "Midpoint quadrature through a curved 840 metre layer"
    input Real up,steps;
    output Real entry,spacing;
  protected
    Real mu,farPoint;
  equation
    mu=160*up;
    entry=sqrt(mu*mu+320*.68+.68*.68)-mu;
    farPoint=sqrt(mu*mu+320*1.52+1.52*1.52)-mu;
    spacing=(farPoint-entry)/max(1,steps);
  end StormLayer;

  model StormPoint "Advect the density field while tracing a second sample toward the sun"
    input Real east,north,up,entry,spacing,index,travelE,travelN,sunE,sunN,sunU;
    output Real x,y,z,height,sx,sy,sz,shadeHeight;
  protected
    Real path,qx,qy,qz;
  equation
    path=entry+(index+.5)*spacing;
    qx=east*path;
    qy=north*path;
    qz=up*path;
    height=(sqrt(qx*qx+qy*qy+(qz+160)*(qz+160))-160-.68)/.84;
    x=qx*.65-travelE*.001;
    y=qy*.65-travelN*.001;
    z=qz*1.7;
    sx=x+sunE*.32;
    sy=y+sunN*.32;
    sz=z+sunU*.32;
    shadeHeight=height+.18;
  end StormPoint;

  model StormOctaves
    input Real x,y,z;
    output Real bx,by,bz,cx,cy,cz,dx,dy,dz;
  equation
    bx=x*2.09+9;
    by=y*2.09+9;
    bz=z*2.09+9;
    cx=x*4.27-13;
    cy=y*4.27-13;
    cz=z*4.27-13;
    dx=x*8.5+21;
    dy=y*8.5+21;
    dz=z*8.5+21;
  end StormOctaves;

  model StormNoise "Blend two displaced noise planes to sample a three dimensional field"
    input Real x,y,z;
    output Real amplitude;
  protected
    Real layer,t,blend;
    SurfaceDetail.TextureNoise low(x=x+layer*31.19,y=y+layer*17.71);
    SurfaceDetail.TextureNoise high(x=x+(layer+1)*31.19,y=y+(layer+1)*17.71);
  equation
    layer=noEvent(floor(z));
    t=z-layer;
    blend=t*t*(3-2*t);
    amplitude=(1-blend)*low.amplitude+blend*high.amplitude;
  end StormNoise;

  model StormDensity
    input Real x,y,z,h;
    output Real density;
  protected
    StormOctaves sites(x=x,y=y,z=z);
    StormNoise a(x=x,y=y,z=z);
    StormNoise b(x=sites.bx,y=sites.by,z=sites.bz);
    StormNoise c(x=sites.cx,y=sites.cy,z=sites.cz);
    StormNoise d(x=sites.dx,y=sites.dy,z=sites.dz);
    SurfaceDetail.Ramp bank(value=.54*a.amplitude+.27*b.amplitude+.13*c.amplitude+.06*d.amplitude,
      lower=.28,upper=.70);
    SurfaceDetail.Ramp base(value=h,lower=0,upper=.26);
    SurfaceDetail.Ramp top(value=h,lower=.78,upper=1);
  equation
    density=bank.fraction*base.fraction*(1-top.fraction);
  end StormDensity;

  model StormTransfer "One front-to-back scattering and extinction step"
    input Real r,g,b,through,east,north,up,dusk,steps,index,travelE,travelN,sunE,sunN,sunU;
    output Real red,green,blue,transmission;
  protected
    Real shade,absorbed,weight,norm;
    StormLayer layer(up=max(0,up)/norm,steps=steps);
    StormPoint site(east=east/norm,north=north/norm,up=max(0,up)/norm,entry=layer.entry,
      spacing=layer.spacing,index=index,travelE=travelE,travelN=travelN,sunE=sunE,sunN=sunN,sunU=sunU);
    StormDensity air(x=site.x,y=site.y,z=site.z,h=site.height);
    StormDensity shadow(x=site.sx,y=site.sy,z=site.sz,h=site.shadeHeight);
  equation
    norm=max(1e-10,sqrt(east^2+north^2+max(0,up)^2));
    shade=exp(-2.6*air.density-1.4*shadow.density);
    absorbed=1-exp(-air.density*layer.spacing*6);
    weight=through*absorbed;
    red=r+weight*(.036+shade*(.39+.34*dusk-.036));
    green=g+weight*(.051+shade*(.43+.14*dusk-.051));
    blue=b+weight*(.071+shade*(.45+.025*dusk-.071));
    transmission=through*(1-absorbed);
  end StormTransfer;

  model StormFlash "A narrow bolt and broad flash on the illuminated cloud shelf"
    input Real east,north,up,clock_s,strike,blink,through;
    output Real red,green,blue;
  protected
    Real az,epoch,line,bolt,arc,shelf,offset;
    SurfaceDetail.Ramp low(value=up,lower=.004,upper=.025);
    SurfaceDetail.Ramp high(value=up,lower=.18,upper=.24);
  equation
    az=atan2(north,east);
    epoch=noEvent(floor(clock_s/14));
    line=strike+.034*sin(up*63+epoch)+.009*sin(up*174);
    offset=atan2(sin(az-line),cos(az-line));
    bolt=exp(-abs(offset)*500)*low.fraction*(1-high.fraction);
    arc=atan2(sin(az-strike),cos(az-strike));
    shelf=exp(-5*arc*arc-8*(up-.22)*(up-.22))*(1-through);
    red=blink*(.72*shelf+2.8*bolt);
    green=blink*(.76*shelf+2.7*bolt);
    blue=blink*(.95*shelf+2.5*bolt);
  end StormFlash;

  model StormResolve "Horizon haze and cloud shadow over the fair-weather background"
    input Real east,north,up,storm,day,ambient,r,g,b,through,sunUp,sunCosine,moonCosine,moonlight;
    input Real clock_s,strike,blink,fairR,fairG,fairB,fairThrough;
    output Real red,green,blue,transmission;
  protected
    Real h,haze,scale,baseR,baseG,baseB;
    EarthSky horizon(rayUp=0,sunUp=sunUp,sunCosine=sunCosine,moonCosine=moonCosine,moonlit=moonlight);
    EarthSky zenith(rayUp=1,sunUp=sunUp,sunCosine=sunCosine,moonCosine=moonCosine,moonlit=moonlight);
    StormFlash flash(east=east,north=north,up=up,clock_s=clock_s,strike=strike,blink=blink,through=through);
  equation
    h=.7*(1-exp(-3.6*max(up,0)^.83));
    haze=.79*exp(-max(up,0)*15);
    scale=storm*ambient*(.45+.55*day);
    baseR=r+through*((1-h)*horizon.red+h*zenith.red);
    baseG=g+through*((1-h)*horizon.green+h*zenith.green);
    baseB=b+through*((1-h)*horizon.blue+h*zenith.blue);
    red=(1-storm)*fairR+scale*((1-haze)*baseR+haze*.22+flash.red);
    green=(1-storm)*fairG+scale*((1-haze)*baseG+haze*.28+flash.green);
    blue=(1-storm)*fairB+scale*((1-haze)*baseB+haze*.30+flash.blue);
    transmission=fairThrough*(1-storm);
  end StormResolve;
  annotation(Documentation(info="<html>
<p><code>AtlasRefresh</code> can reuse an unchanged sky for less than 0.35 s, or 0.075 s when
storm strength exceeds 0.3. Moving the clock backwards invalidates the capture even within
that interval.</p>
</html>"));
end OceanDome;
