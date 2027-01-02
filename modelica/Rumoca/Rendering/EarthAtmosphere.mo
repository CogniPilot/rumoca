within Rumoca.Rendering;
package EarthAtmosphere "Spatial sampling, visibility and transport for local atmospheric volumes"
  model NoiseSite "Smooth trilinear lookup on a periodic 64-cell vapor field"
    input Real x,y,z,octave;
    output Real u,v,w;
  protected
    Real frequency,offset,px,py,pz,fx,fy,fz;
  equation
    frequency = noEvent(if octave < 0.5 then 1 elseif octave < 1.5 then 2.11
      elseif octave < 2.5 then 4.37 elseif octave < 3.5 then 3.77
      elseif octave < 4.5 then 3.51 elseif octave < 5.5 then 3.99
      elseif octave < 6.5 then 8.9 elseif octave < 7.5 then 18.4
      elseif octave < 8.5 then 38.3 elseif octave < 9.5 then 79.3
      elseif octave < 10.5 then 430 elseif octave < 11.5 then 2.1 else 4.3);
    offset = noEvent(if octave < 0.5 then 0 elseif octave < 1.5 then 13.2
      elseif octave < 2.5 then -9.4 else 0);
    px = x*frequency + offset;
    py = y*frequency + offset;
    pz = z*frequency + offset;
    fx = px - noEvent(floor(px));
    fy = py - noEvent(floor(py));
    fz = pz - noEvent(floor(pz));
    u = (noEvent(floor(px)) + fx*fx*(3 - 2*fx) + 0.5)/64;
    v = (noEvent(floor(py)) + fy*fy*(3 - 2*fy) + 0.5)/64;
    w = (noEvent(floor(pz)) + fz*fz*(3 - 2*fz) + 0.5)/64;
  end NoiseSite;

  model Slabs "Low and middle cloud boundaries in kilometres"
    input Real baseM,topM;
    output Real lowBase,lowTop,midBase,midTop;
  equation
    lowBase = baseM/1000;
    lowTop = topM/1000;
    midBase = lowTop + 1.1;
    midTop = lowTop + 2.7;
  end Slabs;

  model CloudBand "Coverage and fractional altitude in the occupied stratum"
    input Real z,lowBase,lowTop,midBase,midTop,lowCover,midCover;
    output Real height,cover,middle,inside;
  protected
    Real base,ceiling;
  equation
    middle = noEvent(if z > lowTop then 1 else 0);
    base = noEvent(if middle > 0 then midBase else lowBase);
    ceiling = noEvent(if middle > 0 then midTop else lowTop);
    cover = noEvent(if middle > 0 then midCover else lowCover);
    height = (z - base)/max(1e-6,ceiling - base);
    inside = noEvent(if cover > 0 and height > 0 and height < 1 then 1 else 0);
  end CloudBand;

  model CloudSite "Advected noise coordinates and resolved octaves at one sample"
    input Real x,y,z,baseM,topM,lowCover,midCover,driftX,driftY,footprint;
    output Real height,cover,inside,u,v,w,broad,medium,small,detail;
  protected
    Slabs slab(baseM=baseM,topM=topM);
    CloudBand band(z=z,lowBase=slab.lowBase,lowTop=slab.lowTop,
      midBase=slab.midBase,midTop=slab.midTop,lowCover=lowCover,midCover=midCover);
    CloudCoordinate site(east_km=x,north_km=y,height=band.height,
      eastDrift_m=driftX,northDrift_m=driftY,middle=band.middle);
    CloudSpectrum spectrum(stride=footprint);
  equation
    height=band.height;
    cover=band.cover;
    inside=band.inside;
    u=site.x;
    v=site.y;
    w=site.z;
    broad=spectrum.broad;
    medium=spectrum.medium;
    small=spectrum.small;
    detail=spectrum.detail;
  end CloudSite;

  model Warp "Displacement of the turbulent core and the eroded boundary"
    input Real x,y,z,noise,fine;
    output Real px,py,pz;
  protected
    Real eddy;
  equation
    eddy = noise - 0.5;
    px = x + noEvent(if fine > 0 then 0.038 else 0.21)*eddy;
    py = y + noEvent(if fine > 0 then 0.035 else -0.14)*eddy;
    pz = z + noEvent(if fine > 0 then -0.057 else 0.18)*eddy;
  end Warp;

  model Curl "Bend the fine structure with decorrelated velocity components"
    input Real x,y,z,nx,ny,nz;
    output Real px,py,pz;
  equation
    px = x + 0.12*(nx - 0.5);
    py = y + 0.12*(ny - 0.5);
    pz = z + 0.12*(nz - 0.5);
  end Curl;

  model VaporMix "Mean field or zero-mean perturbation from the retained octaves"
    input Real n0,n1,n2,n3,w0,w1,w2,w3,fine;
    output Real mass;
  equation
    mass = noEvent(if fine > 0 then 0 else 0.5) +
      w0*(n0 - 0.5) + w1*(n1 - 0.5) + w2*(n2 - 0.5) + w3*(n3 - 0.5);
  end VaporMix;

  model Erode "Only the transition band needs high-frequency detail"
    input Real mass,threshold,shadow,detail;
    output Real enabled;
  equation
    enabled = noEvent(if shadow > 0 or detail <= 0 or abs(mass - threshold) > 0.31 then 0 else 1);
  end Erode;

  model CloudCore "Resolve the low frequencies before requesting erosion samples"
    input Real height,cover,storm,shadow,broad,medium,small,detail,primary,eddy,edge;
    output Real mass,density,erode;
  protected
    VaporMix field(n0=primary,n1=eddy,n2=edge,n3=0,w0=broad,w1=medium,w2=small,w3=0,fine=0);
    CloudDensity core(height=height,coverage=cover,storm=storm,coarse=field.mass,fine=0);
    Erode boundary(mass=field.mass,threshold=core.threshold,shadow=shadow,detail=detail);
  equation
    mass=field.mass;
    density=core.density;
    erode=boundary.enabled;
  end CloudCore;

  model CloudFinish "Perturb only the exposed boundary of a billow"
    input Real height,cover,storm,mass,detail,billow,eddy,grain,swirl,a,b,c;
    output Real density;
  protected
    VaporMix fine(n0=swirl,n1=a,n2=b,n3=c,w0=detail,w1=billow,w2=eddy,w3=grain,fine=1);
    CloudDensity result(height=height,coverage=cover,storm=storm,coarse=mass,fine=fine.mass);
  equation
    density=result.density;
  end CloudFinish;

  model KeyLight "Blend solar and lunar directions at twilight"
    input Real sunX,sunY,sunZ,moonX,moonY,moonZ,illumination;
    output Real x,y,z;
  protected
    Real t,weight,inverseNorm;
  equation
    t = min(1,max(0,-sunZ/0.08));
    weight = noEvent(if illumination > 0 then t*t*(3 - 2*t) else 0);
    inverseNorm = 1/sqrt(max(1e-24,moonX^2 + moonY^2 + moonZ^2));
    x = sunX + (moonX*inverseNorm - sunX)*weight;
    y = sunY + (moonY*inverseNorm - sunY)*weight;
    z = sunZ + (moonZ*inverseNorm - sunZ)*weight;
  end KeyLight;

  model LightTap "Angular quadrature samples for cloud self-shadowing and diffuse skylight"
    input Real index,quality,skylight;
    output Real skyOffset,skyWeight,skyStep,coarse;
  equation
    skyOffset = noEvent(if index < 0.5 then 0.135 else 0.58);
    skyWeight = noEvent(if index < 0.5 then 0.29 else 0.64);
    skyStep = noEvent(if index < 0.5 then 0.09 else 0.19);
    coarse = noEvent(if quality < 1.5 or index > 1 or (skylight > 0 and index > 0) then 1 else 0);
  end LightTap;

  model LightProbe "Position and weight of a directional or upward light sample"
    input Real index,quality,skylight,x,y,z,keyX,keyY,keyZ;
    output Real east,north,up,width,stride,coarse,count;
  protected
    CloudProbe beam(index=index,quality=quality);
    LightTap tap(index=index,quality=quality,skylight=skylight);
  equation
    east=noEvent(if skylight>0 then x else x+keyX*beam.distance_km);
    north=noEvent(if skylight>0 then y else y+keyY*beam.distance_km);
    up=z+noEvent(if skylight>0 then tap.skyOffset else keyZ*beam.distance_km);
    width=noEvent(if skylight>0 then tap.skyWeight else beam.width_km);
    stride=noEvent(if skylight>0 then tap.skyStep else beam.stride_km);
    coarse=tap.coarse;
    count=noEvent(if skylight>0 then CloudBudget.skyCapacity else beam.count);
  end LightProbe;

  model PathSum "Weighted optical path accumulated up to a sample"
    input Real path,width,density;
    output Real total;
  equation
    total=path+width*density;
  end PathSum;

  model Span "Clip the occupied atmospheric path against the opaque hit"
    input Real baseM,topM,lowCover,midCover,eyeZ,rayZ,limitM;
    output Real entry,exitDistance;
  protected
    Slabs slab(baseM=baseM,topM=topM);
    Real bottom,top,dz,a,b,limitKm;
  equation
    bottom = noEvent(if lowCover > 0 then slab.lowBase else slab.midBase);
    top = noEvent(if midCover > 0 then slab.midTop else slab.lowTop);
    limitKm = noEvent(if limitM < 0 then 38 else min(38,limitM*0.001));
    dz = noEvent(if abs(rayZ) < 1e-5 then 1e-5 else rayZ);
    a = (bottom - eyeZ)/dz;
    b = (top - eyeZ)/dz;
    entry = max(0,min(a,b));
    exitDistance = noEvent(if lowCover <= 0 and midCover <= 0 then 0 else min(limitKm,max(a,b)));
  end Span;

  model CloudBudget "Static capacities for bounded quadrature along a view or light ray"
    constant Integer maxSteps=128;
    constant Integer directCapacity=6;
    constant Integer skyCapacity=2;
  end CloudBudget;

  model CloudMarch "Choose the light quadrature once for the visible part of the cloud ray"
    input Real detail,entry,exitDistance;
    output Real enabled,quality,skyEnabled;
  equation
    enabled = noEvent(if entry < exitDistance then 1 else 0);
    quality = min(2,max(0,detail));
    skyEnabled = noEvent(if quality > 0.5 then 1 else 0);
  end CloudMarch;

  model CloudStep "End the march behind opaque cloud or at the clipped scene depth"
    input Real cursor,exitDistance,opacity;
    output Real enabled;
  equation
    enabled = noEvent(if cursor < exitDistance and opacity <= 0.992 then 1 else 0);
  end CloudStep;

  model CloudLighting "Skip secondary rays in cells with negligible vapor"
    input Real mass;
    output Real enabled;
  equation
    enabled = noEvent(if mass < 0.001 then 0 else 1);
  end CloudLighting;

  model Jitter "Interleaved gradient phase in pixel coordinates"
    input Real x,y;
    output Real phase;
  protected
    Real s,t;
  equation
    s = 0.06711*x + 0.005838*y;
    t = 52.982*(s - noEvent(floor(s)));
    phase = t - noEvent(floor(t));
  end Jitter;

  model CloudRay "Quadrature, pixel jitter and scattering angle common to a view ray"
    input Real detail,entry,exitDistance,dx,dy,dz,keyX,keyY,keyZ,pixelX,pixelY,visibilityM;
    output Real enabled,quality,skyEnabled,phase,cosine,visibilityKm;
  protected
    CloudMarch march(detail=detail,entry=entry,exitDistance=exitDistance);
    Jitter pixel(x=pixelX,y=pixelY);
  equation
    enabled=march.enabled;
    quality=march.quality;
    skyEnabled=march.skyEnabled;
    phase=pixel.phase;
    cosine=dx*keyX+dy*keyY+dz*keyZ;
    visibilityKm=visibilityM*0.001;
  end CloudRay;

  model RayPoint "Point on an east, north, up ray in kilometres"
    input Real x,y,z,dx,dy,dz,distance;
    output Real east,north,up;
  equation
    east=x+dx*distance;
    north=y+dy*distance;
    up=z+dz*distance;
  end RayPoint;

  model CloudPoint "Shift the sample inside its interval without changing the optical width"
    input Real x,y,z,dx,dy,dz,distance,width,phase;
    output Real east,north,up;
  protected
    RayPoint p(x=x,y=y,z=z,dx=dx,dy=dy,dz=dz,distance=distance+0.32*(phase-0.5)*width);
  equation
    east=p.east;
    north=p.north;
    up=p.up;
  end CloudPoint;

  model Over "Composite premultiplied radiance or add a straight-alpha segment behind it"
    input Real r,g,b,a,behindR,behindG,behindB,behindA,straight;
    output Real red,green,blue,alpha;
  protected
    Real gain;
  equation
    gain = (1 - a)*noEvent(if straight > 0 then behindA else 1);
    red = r + gain*behindR;
    green = g + gain*behindG;
    blue = b + gain*behindB;
    alpha = a + (1 - a)*behindA;
  end Over;

  model CloudScatter "Accumulate one lit segment behind the foreground cloud"
    input Real height,altitude,distance,width,visibility,density,shade,sky,sunZ,cosine,storm,moonZ,quality;
    input Real r,g,b,a;
    output Real red,green,blue,alpha;
  protected
    CloudSegment cell(height=height,height_km=altitude,range_km=distance,length_km=width,
      visibility_km=visibility,density=density,sunDepth=shade,skyDepth=sky,solarSine=sunZ,
      phaseCosine=cosine,storm=storm,moonlight=moonZ,quality=quality);
    Over layer(r=r,g=g,b=b,a=a,behindR=cell.red,behindG=cell.green,behindB=cell.blue,
      behindA=cell.opacity,straight=1);
  equation
    red=layer.red;
    green=layer.green;
    blue=layer.blue;
    alpha=layer.alpha;
  end CloudScatter;

  model DeckSpan "Skip empty decks for direct and cached shadow integration"
    input Real baseM,topM,lowCover,midCover,middle,count;
    output Real bottom,top,samples;
  protected
    Slabs slab(baseM=baseM,topM=topM);
    Real cover;
  equation
    bottom=noEvent(if middle>0 then slab.midBase else slab.lowBase);
    top=noEvent(if middle>0 then slab.midTop else slab.lowTop);
    cover=noEvent(if middle>0 then midCover else lowCover);
    samples=noEvent(if cover>0 then count else 0);
  end DeckSpan;

  model DeckTap "Midpoint shadow ray through one cloud deck"
    input Real base,top,x,y,z,dx,dy,dz,samples,index;
    output Real east,north,up,width,stride;
  protected
    RayPoint p(x=x,y=y,z=z,dx=dx,dy=dy,dz=dz,distance=(base-z)/dz+(index+0.5)*width);
  equation
    width = (top - base)/(samples*dz);
    stride = min(0.35,width*0.49);
    east=p.east;
    north=p.north;
    up=p.up;
  end DeckTap;

  model ShadowProbe "Project a receiver onto the sea-level shadow field"
    input Real x,y,z,sunX,sunY,sunZ,quality,baseM,atlas;
    output Real east,north,up,count,shade,ambientCount,enabled,capture;
  equation
    up = max(0.035,sunZ);
    east = x - z*sunX/up;
    north = y - z*sunY/up;
    count = noEvent(if atlas>0 then min(12,4+4*quality) else 4+2*min(2,max(0,quality)));
    shade = noEvent(if atlas>0 and quality>=1.5 then 0 else 1);
    ambientCount = noEvent(if atlas>0 then count else 3);
    enabled = noEvent(if sunZ>0 and z<baseM/1000 then 1 else 0);
    capture = noEvent(if sunZ>0 then 1 else 0);
  end ShadowProbe;

  model ShadowCapture "Two camera-centred survey squares share the shadow target"
    input Real u,v,centerX,centerY;
    output Real x,y;
  protected
    Real width;
  equation
    width = noEvent(if u < 0.5 then 12 else 48);
    x = centerX + (2*u - noEvent(floor(2*u)) - 0.5)*width;
    y = centerY + (v - noEvent(floor(v)) - 0.5)*width;
  end ShadowCapture;

  model ShadowLookup "Near and far atlas UVs and their normalized contributions"
    input Real x,y,centerX,centerY;
    output Real nearU,nearV,farU,farV,nearWeight,farWeight;
  protected
    Real dx,dy,reach,nearEdge,farEdge,fade;
  equation
    dx = x - centerX;
    dy = y - centerY;
    reach = max(abs(dx),abs(dy));
    nearU = dx/24 + 0.25;
    nearV = dy/12 + 0.5;
    farU = dx/96 + 0.75;
    farV = dy/48 + 0.5;
    nearEdge = min(1,max(0,(reach - 4.8)/1.1));
    farEdge = min(1,max(0,(reach - 20)/3.5));
    fade = 1 - farEdge*farEdge*(3 - 2*farEdge);
    farWeight = nearEdge*nearEdge*(3 - 2*nearEdge)*fade;
    nearWeight = fade - farWeight;
  end ShadowLookup;

  model ShadowBlend "Blend the direct and diffuse optical paths before computing transmission"
    input Real nearWeight,farWeight,nearSun,nearSky,farSun,farSky;
    output Real beam,ambient;
  equation
    beam=nearWeight*nearSun+farWeight*farSun;
    ambient=nearWeight*nearSky+farWeight*farSky;
  end ShadowBlend;

  model Shaft "Illuminated air path below the lower deck, in kilometres"
    input Real baseM,eyeZ,dx,dy,dz,limitKm,quality,sunX,sunY,sunZ,pixelX,pixelY,atlas;
    output Real distance,fade,cosine,phase,count;
  protected
    Real span,t;
    Jitter pixel(x=pixelX,y=pixelY);
  equation
    span = min(10,min(limitKm,(baseM/1000 - eyeZ)/max(0.001,dz)));
    distance = noEvent(if quality < 0.5 or sunZ <= 0 or dz <= 0 or span < 0.15 then 0 else span);
    t = min(1,max(0,dz/0.11));
    fade = t*t*(3 - 2*t);
    cosine=dx*sunX+dy*sunY+dz*sunZ;
    phase=pixel.phase;
    count=noEvent(if atlas>0 then 16 else 5);
  end Shaft;

  model RayTap "Jittered path quadrature shared by both shadow techniques"
    input Real index,phase,distance,count,x,y,z,dx,dy,dz;
    output Real east,north,up,weight;
  protected
    RayPoint p(x=x,y=y,z=z,dx=dx,dy=dy,dz=dz,distance=(index+phase)*distance/count);
  equation
    east=p.east;
    north=p.north;
    up=p.up;
    weight = 1/count;
  end RayTap;

  model ShaftLight "Horizon-faded in-scattering along a sunlit air path"
    input Real beam,distance,visibilityM,sunZ,cosine,storm,fade;
    output Real red,green,blue,alpha;
  protected
    CloudShaft shaft(sunlit=beam,range_km=distance,visibility_km=visibilityM*0.001,
      solarSine=sunZ,phaseCosine=cosine,storm=storm);
  equation
    red=fade*shaft.red;
    green=fade*shaft.green;
    blue=fade*shaft.blue;
    alpha=fade*shaft.opacity;
  end ShaftLight;

  model FallPlan "Visible precipitation samples in front of the nearest opaque surface"
    input Real rain,snow,hail "Liquid equivalent in millimetres per hour";
    input Real altitudeM,topM,rangeM,solarSine,quality;
    output Real taps,density,frozen,light;
  protected
    Real rate,fade;
  equation
    // A millimetre of liquid equivalent occupies more volume as snow.
    rate = max(0,rain) + 8*max(0,snow) + 3*max(0,hail);
    frozen = 8*max(0,snow)/max(1e-6,rate);
    fade = min(1,max(0,(topM-altitudeM)/200));
    density = fade*min(1,sqrt(rate/18));
    taps = noEvent(if density<=0 or rangeM<1 then 0 elseif quality<0.5 then 3
      elseif quality<1.5 then 4 else 5);
    light = 0.095 + 0.905*min(1,max(0,3*(solarSine+0.1)));
  end FallPlan;

  model FallTap "Project one advected ENU cell onto a finite sight line"
    input Real layer,eyeE,eyeN,eyeU,dx,dy,dz,rangeM,angularWidth;
    input Real windE,windN,travelE,travelN,seconds,density,frozen;
    output Real alpha,grain,blur,crystal,flakeX,flakeY,flakeZ,sampleE,sampleN,sampleU;
  protected
    Real distance,pitch,speed,windGain,phase,x,y,z,i,j,k,key,seed,rx,ry,rz;
    Real east,north,up,along,offset,weight,vx,vy,vz,ax,ay,az,shutter,exposure;
    Real sx,sy,sz,miss,pixel,radius,water,ice,footprint,ink;
  equation
    // Sample staggered shells. Moving the observer changes the sampled world
    // cells, without carrying a screen-space pattern along with the camera.
    distance = 1.85 + layer*(2.2 + 0.38*layer);
    pitch = 0.235 + 0.048*layer;
    speed = (1-frozen)*(8.4+0.9*layer) + frozen*(0.82+0.13*layer);
    windGain = 0.74 + 0.055*layer;
    phase = 1.7*layer + seconds*(1.35+0.13*layer);
    x = (eyeE+distance*dx-windGain*travelE+0.085*frozen*sin(phase))/pitch;
    y = (eyeN+distance*dy-windGain*travelN+0.065*frozen*cos(phase))/pitch;
    z = (eyeU+distance*dz+speed*seconds)/pitch;
    i = noEvent(floor(x));
    j = noEvent(floor(y));
    k = noEvent(floor(z));
    // Integer-valued hash within binary32's exact range, periodic in 256 cells.
    key = 73*(i-noEvent(floor(i/256))*256) + 151*(j-noEvent(floor(j/256))*256)
      + 97*(k-noEvent(floor(k/256))*256);
    seed = key - 1024*noEvent(floor(key/1024));
    rx = seed*(seed+11)/1024;
    ry = seed*(seed+433)/1024;
    rz = seed*(seed+829)/1024;
    east = pitch*(0.25+0.5*(rx-noEvent(floor(rx)))-(x-i));
    north = pitch*(0.25+0.5*(ry-noEvent(floor(ry)))-(y-j));
    up = pitch*(0.25+0.5*(rz-noEvent(floor(rz)))-(z-k));
    sampleE = eyeE + distance*dx + east;
    sampleN = eyeN + distance*dy + north;
    sampleU = eyeU + distance*dz + up;
    offset = east*dx + north*dy + up*dz;
    weight = min(1,max(0,2-8*abs(offset)/pitch))*min(1,max(0,6*(rangeM-distance-offset)));
    // Short exposure along the projected velocity produces a streak, including
    // when the observer is tilted. Flakes have a much smaller shutter interval.
    vx = windGain*windE;
    vy = windGain*windN;
    vz = -speed;
    along = vx*dx+vy*dy+vz*dz;
    ax = vx-along*dx;
    ay = vy-along*dy;
    az = vz-along*dz;
    grain = seed/1024;
    shutter = (0.0055-0.0052*frozen)*(0.7+0.6*grain);
    exposure = min(shutter,max(-shutter,(east*ax+north*ay+up*az)/max(1e-6,ax*ax+ay*ay+az*az)));
    sx = east-offset*dx-exposure*ax;
    sy = north-offset*dy-exposure*ay;
    sz = up-offset*dz-exposure*az;
    miss = sqrt(sx*sx+sy*sy+sz*sz);
    pixel = max(0.0001,distance*angularWidth);
    water = min(1,max(0,0.5+(max(0.38*pixel,0.0011+0.0015*grain)-miss)/pixel));
    // The projected radius, not the observer altitude, controls resolution.
    // Preserve subpixel coverage without inflating each fleck into a solid disc.
    radius = 0.0018+0.0076*grain*grain;
    blur = pixel/radius;
    footprint = miss/(radius+0.75*pixel);
    ice = max(0,1-footprint*footprint);
    crystal = frozen*min(1,max(0,(radius/pixel-1.25)/2));
    flakeX = sx/radius;
    flakeY = sy/radius;
    flakeZ = sz/radius;
    ink = (1-frozen)*water*(0.39-0.11*abs(exposure)/shutter)
      + frozen*0.72*min(1,0.14+radius/pixel)*ice*(crystal+(1-crystal)*ice);
    alpha = density*weight*ink*(0.74+0.26*grain);
  end FallTap;

  model Shelter "Precipitation exclusion at a world sample, including through an open facade"
    input Real east,north,up;
    input Real originE,originN,base,u,v,width,depth,height "Survey corner, facade axis and spans";
    output Real inside,nearby;
  protected
    Real x,y,z,gap;
  equation
    x = (east-originE)*u + (north-originN)*v;
    y = (north-originN)*u - (east-originE)*v;
    z = up-base;
    gap = max(max(max(-x,x-width),max(-y,y-depth)),max(-z,z-height));
    inside = noEvent(if gap<=0 then 1 else 0);
    // The outermost FallTap samples a 16.73 m shell with sub-metre cell jitter.
    nearby = noEvent(if gap<=18 then 1 else 0);
  end Shelter;

  model SnowCrystal "A tumbling hexagonal plate with a central core and paired dendrites"
    input Real x,y,z,dx,dy,dz,seconds,grain,blur,crystal;
    output Real coverage;
  protected
    Real horizontal,across,vertical,spin,c,s,tilt,u,v,along,side;
    Real rib,twig,tip,outline,edge;
  equation
    // Project the ray miss into a tangent frame before folding six sectors.
    horizontal=sqrt(dx*dx+dy*dy);
    across=noEvent(if horizontal<0.001 then x else (dx*y-dy*x)/max(0.001,horizontal));
    vertical=noEvent(if horizontal<0.001 then y else z*horizontal-dz*(dx*x+dy*y)/max(0.001,horizontal));
    spin=grain*53.2+seconds*(2.4*grain-1.2);
    c=cos(spin);
    s=sin(spin);
    tilt=0.44+0.56*abs(sin(grain*91.3+seconds*(0.9+grain)));
    u=abs(c*across+s*vertical);
    v=abs(c*vertical-s*across)/tilt;
    along=max(u,0.5*u+0.8660254*v);
    side=noEvent(if v<=0.57735027*u then v else abs(0.5*v-0.8660254*u));
    rib=max(along-1,side-0.092+0.052*along);
    twig=max(side-0.29,abs(0.8*(along-0.34)-0.6*side)-0.05);
    tip=max(side-0.18,abs(0.8*(along-0.64)-0.6*side)-0.04);
    outline=min(min(rib,along-0.205),min(twig,tip));
    edge=min(1,max(0,0.5-outline/max(0.04,blur)));
    coverage=1-crystal+crystal*(0.09+0.91*edge);
  end SnowCrystal;

  model FallLight "Premultiplied skylight and directional forward scattering from rain and ice"
    input Real dx,dy,dz,sunX,sunY,sunZ,cover,daylight,frozen,grain,opacity,coverage;
    output Real red,green,blue,alpha;
  protected
    Real facing,beam,ambient,warm;
  equation
    facing=max(0,dx*sunX+dy*sunY+dz*sunZ);
    beam=(0.23+0.77*facing^4)*min(1,max(0,4*sunZ))*(1-0.82*cover)*(0.7+0.3*grain);
    ambient=daylight*(0.60+0.13*max(0,-dz)-0.14*cover);
    warm=1-min(1,max(0,3*sunZ));
    alpha=opacity*coverage;
    red=alpha*((0.61+0.24*frozen)*ambient+beam);
    green=alpha*((0.79+0.14*frozen)*ambient+(1-0.18*warm)*beam);
    blue=alpha*(ambient+(1-0.42*warm)*beam);
  end FallLight;

  model RayLimit "Nearest opaque object or open space along a view ray"
    input Real eyeDepth,viewZ,entry,exitDistance;
    output Real limitKm,clipDistance,depthM,receiver;
  protected
    Real axis;
  equation
    axis = max(1e-5,abs(viewZ));
    limitKm = noEvent(if eyeDepth < 0 then 1e7 else eyeDepth*0.001/axis);
    clipDistance = min(limitKm,exitDistance);
    depthM = max(35,entry*1000)*axis;
    receiver = noEvent(if limitKm < 48 then 1 else 0);
  end RayLimit;

  model LayerSample "Select a clear, cached or ray-marched volume for the current eye"
    input Real eyeDepth,viewZ,entry,exitDistance,clipX,clipY,clipW;
    output Real limitKm,clipDistance,depthM,receiver,march,cached,u,v;
  protected
    RayLimit bounds(eyeDepth=eyeDepth,viewZ=viewZ,entry=entry,exitDistance=exitDistance);
    Real scale;
  equation
    limitKm = bounds.limitKm;
    clipDistance = bounds.clipDistance;
    depthM = noEvent(if eyeDepth>=0 then 0 else bounds.depthM);
    receiver = bounds.receiver;
    cached = noEvent(if clipDistance>entry and limitKm>=exitDistance and
      max(abs(clipX),abs(clipY))<clipW then 1 else 0);
    march = noEvent(if clipDistance>entry then 1-cached else 0);
    scale = 0.5/max(1e-15,clipW);
    u = clipX*scale+0.5;
    v = clipY*scale+0.5;
    annotation(Documentation(info="<html><p>The cached view stores the whole cloud column. Sample it only for an unobstructed ray within the saved frustum. An opaque surface inside the layer needs a shorter integration. A surface before the entry receives only atmospheric lighting.</p></html>"));
  end LayerSample;

  model DisplayLayer "Receiver shadow with shaft light in front of the cloud layer"
    input Real r,g,b,a,beam,airR,airG,airB,airAlpha;
    output Real red,green,blue,alpha;
  protected
    Real opacity,gain,amount;
  equation
    opacity = 1 - (1 - a)*sqrt(max(0,beam));
    amount = airAlpha + (1 - airAlpha)*opacity;
    alpha = noEvent(if amount<0.001 then 0 else amount);
    gain = 1/max(0.001,alpha);
    red = gain*(airR + (1 - airAlpha)*r);
    green = gain*(airG + (1 - airAlpha)*g);
    blue = gain*(airB + (1 - airAlpha)*b);
  end DisplayLayer;
  annotation(Documentation(info="<html>
<p><code>NoiseSite</code> maps spatial samples into a periodic field with 64 cells per axis.
For repeated views of the same cloud, keep the octave and spatial reference fixed as the eye
moves.</p>
</html>"));
end EarthAtmosphere;
