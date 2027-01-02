within Rumoca.Rendering;
package SurfaceDetail "Continuous material detail across adjacent scenery tiles"
  model Reflection "Select metallic and polished transparent surfaces for reflected detail"
    input Real metalness, roughness, transparent;
    output Real reflective;
  equation
    reflective = if noEvent(metalness > 0.54 or (transparent > 0 and roughness < 0.23)) then 1 else 0;
  end Reflection;

  model ReflectionRay "Reflect a unit eye-to-point ray in the local surface frame"
    input Real viewX,viewY,viewZ,nx,ny,nz,front,sunX,sunY,sunZ,upX,upY,upZ;
    output Real rx,ry,rz,viewCos,solarCosine,lunarCosine,elevation,solarHeight;
  protected
    Real incidence;
  equation
    incidence=nx*viewX+ny*viewY+nz*viewZ;
    rx=viewX-2*incidence*nx;
    ry=viewY-2*incidence*ny;
    rz=viewZ-2*incidence*nz;
    elevation=rx*upX+ry*upY+rz*upZ;
    solarCosine=rx*sunX+ry*sunY+rz*sunZ;
    solarHeight=sunX*upX+sunY*upY+sunZ*upZ;
    viewCos=noEvent(if front>0 then abs(incidence) else -abs(incidence));
    lunarCosine=-solarCosine;
  end ReflectionRay;

  model AirframeFootprint "Project the shadow mask and locate its four penumbra samples"
    input Real clipX,clipY;
    output Real u,v,right,left,above,below,visible;
  protected
    constant Real radius=0.00084;
  equation
    u=clipX*0.5+0.5;
    v=clipY*0.5+0.5;
    visible=noEvent(if abs(clipX)<1 and abs(clipY)<1 then 1 else 0);
    right=u+radius;
    left=u-radius;
    above=v+radius;
    below=v-radius;
  end AirframeFootprint;

  model SurfacePath "Combine water and atmospheric extinction on one view ray"
    input Real observer_m,eyeHeight,pointHeight,range_m,sunUp,visibility_m;
    output Real path,depth,fill,haze;
  protected
    WaterPath water(eyeHeight=eyeHeight,pointHeight=pointHeight,range_m=range_m,sunUp=sunUp);
    AerialPerspective sky(eyeHeight_m=observer_m,rayUp=0,airRange_m=max(0,range_m-water.path),
      visibility_m=visibility_m);
  equation
    path=water.path;
    depth=water.depth;
    fill=water.fill;
    haze=noEvent(if visibility_m>0 then max(water.haze,sky.weatherHaze) else water.haze);
  end SurfacePath;

  model SurfaceEmission "Accumulate directed lamp light and emissive texture radiance"
    input Real litR,litG,litB,baseR,baseG,baseB,glowR,glowG,glowB,lampR,lampG,lampB,path,fill,haze;
    output Real red,green,blue;
  protected
    ScenePixel sampleColor(litRed=litR,litGreen=litG,litBlue=litB,waterPath=path,fill=fill,haze=haze,
      glowRed=glowR+baseR*lampR,glowGreen=glowG+baseG*lampG,glowBlue=glowB+baseB*lampB);
  equation
    red=sampleColor.red;
    green=sampleColor.green;
    blue=sampleColor.blue;
  end SurfaceEmission;

  model RoomSource "A luminaire from an ENU scene, ranked in the renderer's Y-up camera frame"
    input Real eyeX,eyeY,eyeZ,east,north,up,reach,candela,r,g,b,sunUp,shelter;
    output Real x,y,z,radius,red,green,blue,priority;
  protected
    Ramp daylight(value=sunUp,lower=-0.07,upper=0.26);
    Ramp distant(value=priority,lower=28^2,upper=42^2);
    Real power;
  equation
    x=east;
    y=up;
    z=-north;
    priority=(x-eyeX)^2+(y-eyeY)^2+(z-eyeZ)^2;
    power=candela*(1-0.94*daylight.fraction*(1-shelter))*(1-distant.fraction);
    radius=noEvent(if power>0 then reach else 0);
    red=r*power;
    green=g*power;
    blue=b*power;
  end RoomSource;

  model RoomLight "Soft finite luminaires, floor separation and a small diffuse interreflection term"
    input Real x,y,z,nx,ny,nz,lightX,lightY,lightZ,radius,lightR,lightG,lightB,r,g,b;
    output Real red,green,blue;
  protected
    Real dx,dy,dz,d2,cosine,falloff,bounce,gain;
    Ramp above(value=-dy,lower=0.14,upper=0.36);
    Ramp below(value=dy,lower=2.85,upper=3.24);
  equation
    dx=lightX-x;
    dy=lightY-y;
    dz=lightZ-z;
    d2=dx^2+dy^2+dz^2;
    cosine=max(0,(nx*dx+ny*dy+nz*dz)/sqrt(0.015+d2));
    falloff=max(0,1-d2/max(0.01,radius^2))^2;
    bounce=0.024/(2+d2);
    gain=falloff*(1-above.fraction)*(1-below.fraction)*(bounce+0.18*cosine/(0.38+d2));
    red=r+gain*lightR;
    green=g+gain*lightG;
    blue=b+gain*lightB;
  end RoomLight;

  model RoomGlow "Visible fixture diffusers at dusk, retaining the authored low-emission finishes"
    input Real r,g,b,sunUp;
    output Real red,green,blue;
  protected
    Ramp daylight(value=sunUp,lower=-0.07,upper=0.26);
    Ramp fixture(value=max(r,max(g,b)),lower=0.35,upper=0.6);
    Real boost;
  equation
    boost=1+fixture.fraction*(0.56-1.43*daylight.fraction);
    red=r*boost;
    green=g*boost;
    blue=b*boost;
  end RoomGlow;

  model SurfaceCell "Reproducible sample at an integer texture coordinate"
    input Real i,j;
    output Real value;
  protected
    Real x,y,row,seed,mixed;
  equation
    // Keep both integer permutations below 2^24. Adjacent cells must agree
    // on a shared corner even after floating point instruction contraction.
    x=i-2048*noEvent(floor(i/2048));
    y=j-2048*noEvent(floor(j/2048));
    row=x*(2*x+107)+137*y+73;
    seed=row-2048*noEvent(floor(row/2048));
    mixed=seed*(2*seed+191)+53*x+79*y;
    value=mixed/2048-noEvent(floor(mixed/2048));
  end SurfaceCell;

  model TextureNoise "Smooth value noise over the horizontal texture plane"
    input Real x,y;
    output Real amplitude;
  protected
    Real i,j,u,v;
    SurfaceCell a(i=i,j=j),b(i=i+1,j=j),c(i=i,j=j+1),d(i=i+1,j=j+1);
  equation
    i=noEvent(floor(x));
    j=noEvent(floor(y));
    u=(x-i)^2*(3-2*(x-i));
    v=(y-j)^2*(3-2*(y-j));
    amplitude=(1-v)*((1-u)*a.value+u*b.value)+v*((1-u)*c.value+u*d.value);
  end TextureNoise;

  model TextureCloud "Four bands of correlated variation"
    input Real x,y;
    output Real amplitude;
  protected
    TextureNoise low(x=x,y=y);
    TextureNoise medium(x=2.1*x,y=2.1*y);
    TextureNoise fine(x=4.3*x,y=4.3*y);
    TextureNoise high(x=8.9*x,y=8.9*y);
  equation
    amplitude=.53*low.amplitude+.27*medium.amplitude+.13*fine.amplitude+.07*high.amplitude;
  end TextureCloud;

  model Ramp "Clamped cubic transition between two limits"
    input Real value,lower,upper;
    output Real fraction;
  protected
    Real u;
  equation
    u=min(1,max(0,(value-lower)/(upper-lower)));
    fraction=u*u*(3-2*u);
  end Ramp;

  model Impact "Expanding capillary ring around a raindrop, stable in world metres"
    input Real x,z,seconds,rain,pixel;
    output Real dx,dz,foam;
  protected
    Real u,v,i,j,seed,clock,phase,birth,h,k,a,b,r,offset,width,strength,slope;
  equation
    u=(0.8*x+0.6*z)/0.54;
    v=(-0.6*x+0.8*z)/0.54;
    i=noEvent(floor(u));
    j=noEvent(floor(v));
    seed=127.1*i+311.7*j;
    clock=seconds*(0.72+1.8*rain)+17.35*sin(seed);
    phase=clock-noEvent(floor(clock));
    birth=seed+7.17*noEvent(floor(clock));
    h=21.9*sin(birth);
    k=35.7*sin(birth+9.3);
    a=0.54*(u-i-0.5)-0.20*(h-noEvent(floor(h))-0.5);
    b=0.54*(v-j-0.5)-0.20*(k-noEvent(floor(k))-0.5);
    r=sqrt(a*a+b*b+0.000001);
    width=0.006+0.38*pixel;
    offset=(r-0.165*phase)/width;
    strength=rain*(1-phase)*min(1,0.013/width)*max(0,1-10*pixel)/(1+offset*offset);
    slope=0.44*strength*offset/r;
    dx=(0.8*a-0.6*b)*slope;
    dz=(0.6*a+0.8*b)*slope;
    foam=0.22*strength;
  end Impact;

  model SeasonCover "Phenology and the settled snow beneath a fresh weather layer"
    input Real x,y,z,exposure,evergreen,r,g,b,pack;
    input Real spring,autumn,winter,snowline;
    output Real red,green,blue,cover;
  protected
    TextureNoise patch(x=.043*x+.027*z,y=.069*z-.022*x);
    Ramp snow(value=y+160*(patch.amplitude-.5),lower=snowline-210,upper=snowline+150);
    Real ground,crown,leaves,flush,gold,dormant,brightness,ice;
  equation
    ground=noEvent(if exposure>1.5 and exposure<2.5 then 1 else 0);
    crown=noEvent(if exposure>3.5 then 1 else 0);
    leaves=crown*(1-evergreen);
    flush=spring*(.35*ground+.67*leaves);
    gold=autumn*(.39*ground+leaves);
    dormant=winter*(.56*ground+.92*leaves);
    brightness=.22*r+.67*g+.11*b;
    red=r*(1-.75*gold-.66*dormant)+brightness*(.26*flush+(1.32+.74*patch.amplitude)*gold+.75*dormant);
    green=g*(1-.81*gold-.81*dormant)+brightness*(.28*flush+(.17+.91*patch.amplitude)*gold+.38*dormant);
    blue=b*(1-.74*gold-.65*dormant-.20*flush)+brightness*(.045*gold+.20*dormant);
    ice=snow.fraction*noEvent(if exposure<1.5 then .32 elseif exposure<2.5 then .91
      elseif exposure<3.5 then .77 else .53+.17*evergreen);
    cover=1-(1-pack)*(1-ice);
  end SeasonCover;

  model Deposit "Patchy water in paving depressions and snow retained on upward-facing exterior materials"
    input Real x,z,pixel,nx,ny,nz,r,g,b,rough,metal;
    input Real exposure "1 hardscape, 2 porous ground, 3 roof, 4 tree canopy";
    input Real water,pack,rain,seconds;
    output Real red,green,blue,roughness,metallic,normalX,normalY,normalZ,reflection;
  protected
    TextureNoise bed(x=0.38*x+0.23*z,y=-0.31*x+0.53*z);
    TextureNoise rim(x=1.71*x-0.24*z+13.5,y=1.63*z+0.42*x);
    TextureNoise grit(x=6.7*x+5.6,y=7.3*z);
    Ramp up(value=ny,lower=0.48,upper=0.91);
    Ramp level(value=ny,lower=0.92,upper=0.998);
    Ramp basin(value=0.29+0.14*water-relief,lower=-edge,upper=edge);
    Ramp frost(value=pack*1.13-0.75*relief,lower=-0.04,upper=0.2);
    Impact ring(x=x,z=z,seconds=seconds,rain=rain,pixel=pixel);
    Real outside,paved,retained,relief,edge,drift,ice,wet,pool,gain,shine,ax,ay,az,inv;
  equation
    outside=noEvent(if exposure>0.5 then up.fraction else 0);
    paved=noEvent(if exposure>0.5 and exposure<1.5 then 1 else 0);
    retained=noEvent(if exposure>1.5 and exposure<2.5 then 1.15 else 1);
    relief=0.61*bed.amplitude+0.28*rim.amplitude+0.11*grit.amplitude;
    edge=min(0.22,0.013+0.78*pixel);
    drift=0.62+0.17*rim.amplitude+0.11*grit.amplitude;
    ice=outside*min(1,pack*5)*min(1,retained*frost.fraction);
    wet=outside*water*(1-ice);
    pool=paved*level.fraction*basin.fraction*sqrt(water)*(1-ice);
    gain=(1-0.36*wet)*(1-0.58*pool)*(1-0.95*ice);
    shine=pool*ring.foam;
    red=r*gain+0.90*drift*ice+shine;
    green=g*gain+0.95*drift*ice+shine;
    blue=b*gain+drift*ice+shine;
    roughness=(1-ice)*((1-pool)*rough*(1-0.35*wet)+pool*0.075)+ice*0.87;
    metallic=metal*(1-ice)*(1-pool)+pool*0.12;
    ax=nx*(1-0.97*pool)+pool*ring.dx;
    ay=ny*(1-pool)+pool;
    az=nz*(1-0.97*pool)+pool*ring.dz;
    inv=1/sqrt(max(1e-10,ax*ax+ay*ay+az*az));
    normalX=ax*inv;
    normalY=ay*inv;
    normalZ=az*inv;
    reflection=pool;
  end Deposit;

  model FilmBlend "Fractional sky reflection along a receding or subpixel puddle edge"
    input Real r,g,b,finishR,finishG,finishB,reflective,pool;
    output Real red,green,blue;
  protected
    Real amount;
  equation
    amount=max(reflective,pool);
    red=r+amount*(finishR-r);
    green=g+amount*(finishG-g);
    blue=b+amount*(finishB-b);
  end FilmBlend;

  model PavementGrain "World-anchored aggregate and the footprint of the near repair pass"
    input Real x,y,pixel,range_m;
    output Real red,green,blue,detail;
  protected
    TextureNoise age(x=.037*x+.029*y,y=-.029*x+.037*y);
    TextureNoise fade(x=4*x/31,y=4*y/31);
    Ramp aggregate(value=pixel,lower=.006,upper=.024);
    Ramp pores(value=pixel,lower=.035,upper=.19);
    Ramp farField(value=range_m,lower=90,upper=240);
    Ramp coarse(value=pixel,lower=.55,upper=2.5);
    Real i,j,a,b,c,u,v,w,offset,seed,grain,mottle,warm;
  equation
    i=noEvent(floor(89*x));
    j=noEvent(floor(89*y));
    a=.1031*i;
    b=.1030*j;
    c=.0973*i;
    u=a-noEvent(floor(a));
    v=b-noEvent(floor(b));
    w=c-noEvent(floor(c));
    offset=u*(v+33.33)+v*(w+33.33)+w*(u+33.33);
    seed=(u+v+2*offset)*(w+offset);
    grain=seed-noEvent(floor(seed))-.5;
    mottle=.26*(age.amplitude-.5)+.24*(fade.amplitude-.5);
    warm=.07*(fade.amplitude-.5)+.04*(age.amplitude-.5);
    green=1+(1-coarse.fraction)*mottle+.23*grain*(1-aggregate.fraction);
    red=green*(1+warm*(1-coarse.fraction));
    blue=green*(1-warm*(1-coarse.fraction));
    detail=(1-pores.fraction)*(1-farField.fraction);
  end PavementGrain;

  model PavementFissures "Branching tar repairs across adjacent road tiles"
    input Real x,y,pixel;
    output Real seal;
  protected
    // The survey runway's 31 m albedo uses nine main and 23 secondary
    // noise cells. Keep that scale in metres independent of each glTF UV.
    TextureNoise bendX(x=34*x/31,y=34*y/31);
    TextureNoise bendY(x=25*x/31+23,y=25*y/31+23);
    TextureNoise warp(x=138*x/31,y=119*y/31);
    TextureNoise main(x=9*qx/31,y=9*qy/31);
    TextureNoise secondary(x=23*qx/31+17,y=23*qy/31+17);
    TextureNoise breadth(x=85*x/31,y=85*y/31);
    TextureNoise repairs(x=5*x/31+9,y=5*y/31+9);
    Real qx,qy,fault,fork,width,aa,split,branch;
    Ramp seam(value=fault,lower=max(0,width-aa),upper=width+aa);
    Ramp edge(value=fork,lower=max(0,.004-.24*pixel),upper=.006+.24*pixel);
  equation
    qx=x+.279*(bendX.amplitude-.5)+.062*(warp.amplitude-.5);
    qy=y+.279*(bendY.amplitude-.5)-.062*(warp.amplitude-.5);
    fault=abs(main.amplitude-.48);
    fork=abs(secondary.amplitude-.5);
    width=.0024+.004*breadth.amplitude;
    aa=.0005+.10*pixel;
    split=(1-seam.fraction)*min(1,width/aa);
    branch=(1-edge.fraction)*max(0,1-fault/.12)*.006/(.006+.24*pixel);
    seal=max(split,.72*branch)*min(1,max(0,4*repairs.amplitude-1.46));
  end PavementFissures;

  model PavementTint "Sealant, bitumen patches and chipped rims over the existing aggregate PBR maps"
    input Real x,y,pixel,detail,seal,rough;
    output Real red,green,blue,roughness;
  protected
    TextureNoise chip(x=9.6*x,y=10.7*y);
    TextureNoise spall(x=2.7*x+18,y=3.2*y);
    TextureNoise bed(x=.38*x+.23*y,y=-.31*x+.53*y);
    TextureNoise repair(x=.38*x-.23*y,y=.13*x+.43*y);
    Real lip,defect,aa,tar;
    Ramp patch(value=repair.amplitude+.045*chip.amplitude,lower=.79-aa,upper=.81+aa);
    Ramp pothole(value=defect,lower=.855-aa,upper=.885+aa);
    Ramp edge(value=defect,lower=.815-aa,upper=.85+aa);
  equation
    aa=.35*pixel;
    defect=.70*(1-bed.amplitude)+.23*spall.amplitude+.16*chip.amplitude;
    lip=(edge.fraction-pothole.fraction)*(.08+.41*(chip.amplitude-.5));
    tar=max(.36*patch.fraction,seal);
    green=1+detail*max(-.83,lip-.79*pothole.fraction-.62*tar);
    red=green*(1-.022*tar*detail);
    blue=green*(1+.022*tar*detail);
    roughness=rough+detail*(tar*(.44-rough)+(1-tar)*pothole.fraction*(.96-rough));
  end PavementTint;

  model GrassTint "Range-filtered grass, preserving aerial albedo when supplied"
    input Real x,y,pixel,range_m,baked;
    output Real red,green,blue;
  protected
    TextureCloud dryness(x=.25*x,y=.25*y);
    TextureNoise texture(x=5.2*x,y=5.2*y);
    Ramp fine(value=pixel,lower=.04,upper=.2);
    Ramp broad(value=pixel,lower=.8,upper=4);
    Ramp farField(value=range_m,lower=180,upper=1400);
    Real gain;
  equation
    gain=1+.47*(dryness.amplitude-.5)*(1-broad.fraction)+.24*(texture.amplitude-.5)*(1-fine.fraction);
    red=gain*(baked+(1-baked)*(.58+.34*farField.fraction));
    green=gain*(baked+(1-baked)*(.69+.29*farField.fraction));
    blue=gain*(baked+(1-baked)*(.57+.38*farField.fraction));
  end GrassTint;

  model TreeCycle "Looping keyframes of normalized displacement along and across the wind"
    input Real cycles;
    output Real sway,twist;
  protected
    Real f,k0,k1,k2,k3,k4,k5,k6,k7;
  equation
    f=noEvent(8*(cycles-floor(cycles)));
    k0=max(0,1-min(f,8-f));
    k1=max(0,1-abs(f-1));
    k2=max(0,1-abs(f-2));
    k3=max(0,1-abs(f-3));
    k4=max(0,1-abs(f-4));
    k5=max(0,1-abs(f-5));
    k6=max(0,1-abs(f-6));
    k7=max(0,1-abs(f-7));
    sway=.89*k0+1.11*k1+1.03*k2+.90*k3+.89*k4+.78*k5+.55*k6+.57*k7;
    twist=.15*k0+.11*k1-.02*k2-.11*k3-.15*k4-.10*k5+.02*k6+.09*k7;
  end TreeCycle;

  model TreeBend "Blend slow sway and faster gusts by wind load, in east and south axes"
    input Real seconds, windEast, windNorth, originX, originZ;
    output Real leanX, leanZ;
  protected
    Real phase,speed2,load,scale,along,across;
    TreeCycle slow(cycles=.214*seconds+phase);
    TreeCycle gust(cycles=.361*seconds+1.27*phase);
  equation
    // Both cycles follow simulation time. Changing wind speed blends their
    // weights without resetting a tree or advancing its phase on a tile load.
    phase=.034*originX+.051*originZ;
    speed2=windEast^2+windNorth^2;
    load=speed2/(42.25+speed2);
    scale=.095*load/sqrt(max(1e-6,speed2));
    along=scale*((1-load)*slow.sway+load*gust.sway);
    across=scale*((1-load)*slow.twist+load*gust.twist);
    leanX=windEast*along-windNorth*across;
    leanZ=-windNorth*along-windEast*across;
  end TreeBend;

  model TreeRange "Overlapping crown coverage and local wind response from one root distance"
    input Real eyeX,eyeY,eyeZ,originX,originY,originZ;
    output Real nearTree,gain,fadeStart,fadeEnd;
  protected
    Real rangeM;
  equation
    rangeM=sqrt((eyeX-originX)^2+(eyeY-originY)^2+(eyeZ-originZ)^2);
    fadeStart=50;
    fadeEnd=80;
    nearTree=max(0,min(1,(fadeEnd-rangeM)/(fadeEnd-fadeStart)));
    gain=max(0,min(1,(fadeStart-rangeM)/20));
  end TreeRange;

  model TreeDither "Signed fade for a complementary four-by-four screen door pattern"
    input Real coverage,detail "Detail is +1 for branches, -1 for proxies, 0 for single meshes";
    output Real level "Positive drops the highest thresholds, negative drops the lowest";
  protected
    Real samples;
  equation
    samples=noEvent(floor(16*coverage+.5));
    level=noEvent(if detail>0 then 16-samples elseif detail<0 then -samples else 0);
  end TreeDither;

  model TreeMask "Complementary four-by-four ordered coverage on colour and shadow targets"
    input Real pixelX,pixelY,coverage,detail "Detail is +1 for branches, -1 for proxies, 0 for single meshes";
    output Real keepPixel;
  protected
    Real x,y,x0,y0,x1,y1,threshold;
    TreeDither fade(coverage=coverage,detail=detail);
  equation
    x=noEvent(floor(pixelX));
    y=noEvent(floor(pixelY));
    x0=x-2*noEvent(floor(x/2));
    y0=y-2*noEvent(floor(y/2));
    x1=noEvent(floor(x/2))-2*noEvent(floor(x/4));
    y1=noEvent(floor(y/2))-2*noEvent(floor(y/4));
    threshold=4*(2*abs(x0-y0)+y0)+2*abs(x1-y1)+y1;
    keepPixel=noEvent(if threshold+fade.level>=0 and threshold+fade.level<16 then 1 else 0);
  end TreeMask;

  model BladeMotion "Collapse from the tip with range, seasonal snow or fresh accumulation"
    input Real seconds,windEast,windNorth,x,y,z,rise,stiffness,eyeX,eyeY,eyeZ;
    input Real pack,winter,snowline;
    output Real pointX,pointY,pointZ;
  protected
    Real root,range_m,visible,wind,ripple,bend;
    Ramp farField(value=range_m,lower=.51*Turf.reach,upper=Turf.reach);
    Ramp buried(value=root,lower=snowline-200,upper=snowline+130);
  equation
    root=y-rise;
    range_m=sqrt((x-eyeX)^2+(root-eyeY)^2+(z-eyeZ)^2);
    visible=(1-farField.fraction)*(1-.25*winter)*(1-min(1,pack*1.7))*(1-buried.fraction);
    wind=sqrt(windEast^2+windNorth^2);
    ripple=.77+.16*sin(seconds*4.5-.68*x+.44*z)+.07*sin(seconds*7.9+z*2.8);
    bend=visible*rise*rise*(1.38-stiffness)*ripple*6.0/(5+wind);
    pointX=x+windEast*bend;
    pointY=root+rise*visible-.005-.09*(1-visible)^3;
    pointZ=z-windNorth*bend;
  end BladeMotion;

  model TreeMotion "Flex a rooted tree in its rotated and scaled instance frame"
    input Real seconds, windEast, windNorth;
    input Real role "1 bark, 2 canopy";
    input Real x, y, z "Local coordinates above the root, normalized or in metres";
    input Real originX, originY, originZ, height, axisXX, axisXZ, axisZX, axisZZ;
    input Real eyeX, eyeY, eyeZ;
    output Real pointX, pointZ, coverage;
  protected
    TreeBend bend(seconds=seconds,windEast=windEast,windNorth=windNorth,
      originX=originX,originZ=originZ);
    TreeRange view(eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ,originX=originX,originY=originY,originZ=originZ);
    Real flex, ripple, flutter, dx, dz;
  equation
    // Start with a stiff base. On older metre-scale models above one local
    // unit the crown moves with the tilt of the stem.
    flex=view.gain*height*max(0,y)*min(1,max(0,y));
    coverage=view.nearTree;
    flutter=1.14*seconds+.64*y+.8*x+.96*z+.032*originX;
    ripple=noEvent(max(0,role-1)*.16*(1-4*abs(flutter-floor(flutter)-.5)));
    dx=flex*(bend.leanX-ripple*bend.leanZ);
    dz=flex*(bend.leanZ+ripple*bend.leanX);
    pointX=x+(axisXX*dx+axisXZ*dz)/max(1e-8,axisXX^2+axisXZ^2);
    pointZ=z+(axisZX*dx+axisZZ*dz)/max(1e-8,axisZX^2+axisZZ^2);
  end TreeMotion;

  model CrownTint "Clusters of leaves and open silhouettes at grazing incidence"
    input Real x,y,height,viewCos;
    output Real red,green,blue,coverage;
  protected
    Real u,v,brightness;
    TextureCloud leaves(x=1.8*u,y=1.8*v);
    TextureNoise patch(x=.087*u,y=.087*v);
  equation
    u=x+.72*height;
    v=y+.49*height;
    brightness=.43+1.22*leaves.amplitude;
    red=brightness*(.71+.71*patch.amplitude);
    green=brightness*(.85+.27*patch.amplitude);
    blue=brightness*(.96-.14*patch.amplitude);
    coverage=noEvent(if max(leaves.amplitude-.24,abs(viewCos)-.49)<0 then 0 else 1);
  end CrownTint;

  model AirframeTint "Four-tap ground coverage of a low-flying aircraft"
    input Real rightMask,leftMask,topMask,bottomMask,sunUp,height;
    output Real red,green,blue;
  protected
    Ramp lit(value=sunUp,lower=.02,upper=.3);
    Ramp penumbra(value=height,lower=80,upper=270);
    Real shade;
  equation
    shade=.25*(rightMask+leftMask+topMask+bottomMask)*lit.fraction*(1-penumbra.fraction);
    red=1-.79*shade;
    green=1-.745*shade;
    blue=1-.67*shade;
  end AirframeTint;

  model LampProjection "Camera-facing glare patch with angular half-width 0.4"
    input Real lampX,lampY,lampZ,eyeX,eyeY,eyeZ,beamX,beamY,beamZ,cutoff,reach;
    input Real sourceR,sourceG,sourceB,cornerX,cornerY,viewX,viewY,viewZ;
    output Real red,green,blue,visible,distance_m,axisCos,deltaX,deltaY,x,y,z;
  protected
    EarthOptics.LampSight sight(lampX=lampX,lampY=lampY,lampZ=lampZ,eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ,
      beamX=beamX,beamY=beamY,beamZ=beamZ,cutoff=cutoff,reach=reach);
    EarthOptics.LampColor tint(r=sourceR,g=sourceG,b=sourceB,strength=1);
  equation
    red=tint.red;
    green=tint.green;
    blue=tint.blue;
    distance_m=sight.distance_m;
    axisCos=sight.axisCos;
    visible=noEvent(if distance_m<reach then sight.directed else 0);
    deltaX=cornerX*0.8;
    deltaY=cornerY*0.8;
    x=viewX+deltaX*distance_m;
    y=viewY+deltaY*distance_m;
    z=viewZ+EarthOptics.lensClearance;
  end LampProjection;

  model RiverRay "Range-filtered ripples and reflected sky direction in ENU"
    input Real x,y,clock_s,range_m,dxX,dxY,dyX,dyY,rayX,rayY,rayZ;
    output Real east,north,up,viewCos,ripple;
  protected
    Real qx,qy,pixel,chopX,chopY,nx,ny,nz,dotView;
    Ramp footprint(value=pixel,lower=.15,upper=1.1);
    Ramp nearField(value=range_m,lower=60,upper=450);
    Ramp farField(value=range_m,lower=350,upper=1700);
    TextureNoise shortX(x=qx+.42*clock_s,y=qy+.42*clock_s);
    TextureNoise shortY(x=2.2*qx-.77*clock_s,y=2.2*qy-.77*clock_s);
    TextureNoise longX(x=.027*x+.08*clock_s,y=.027*y+.08*clock_s);
    TextureNoise longY(x=.027*y-.11*clock_s,y=.027*x-.11*clock_s);
  equation
    qx=.51*x;
    qy=1.7*y;
    pixel=sqrt(max((.51*dxX)^2+(1.7*dxY)^2,(.51*dyX)^2+(1.7*dyY)^2));
    ripple=(1-footprint.fraction)*(1-nearField.fraction);
    chopX=.09*((shortX.amplitude-.5)*ripple+.13*(longX.amplitude-.5)*(1-farField.fraction));
    chopY=.15*((shortY.amplitude-.5)*ripple+.13*(longY.amplitude-.5)*(1-farField.fraction));
    ny=1/sqrt(1+chopX^2+chopY^2);
    nx=ny*chopX;
    nz=ny*chopY;
    dotView=nx*rayX+ny*rayY+nz*rayZ;
    viewCos=abs(dotView);
    east=rayX-2*nx*dotView;
    north=2*nz*dotView-rayZ;
    up=abs(rayY-2*ny*dotView);
  end RiverRay;

  partial model ReflectingSurface "View footprint and reflected-sky address for a surveyed mesh"
    input Real x(unit="m"),y(unit="m"),z(unit="m") "Surface position in east, up, south axes";
    input Real eyeX(unit="m"),eyeY(unit="m"),eyeZ(unit="m") "Camera in the same frame";
    input Real dxX,dxZ,dyX,dyZ "Horizontal increments in metres across and down one pixel";
    input Real clock_s(unit="s"),sunE,sunN,sunUp "Time and unit solar direction in ENU";
    output Real east,north,up "Unit direction used for the reflected sky and cloud layers";
    output Real u,v,range_m(unit="m"),cosine "Sky address, camera range and solar alignment";
  protected
    SceneFrame.Enu point(x=x,y=y,z=z);
    SceneFrame.Enu eye(x=eyeX,y=eyeY,z=eyeZ);
    WaterView.WaterFootprint footprint(east=point.east,north=point.north,up=point.up,
      eyeE=eye.east,eyeN=eye.north,eyeU=eye.up,deDx=dxX,dnDx=-dxZ,deDy=dyX,dnDy=-dyZ,
      clock_s=clock_s,elapsed_s=clock_s);
    OceanDome.DomeAddress sky(east=east,north=north,up=up);
  equation
    range_m=footprint.range_m;
    u=sky.u;
    v=sky.v;
  end ReflectingSurface;

  model RiverView "Look up the sky reflected by short ripples on inland water"
    extends ReflectingSurface;
    output Real viewCos,ripple;
  protected
    // The ripple field is anchored in east and south. RiverRay takes the
    // incident ray from camera to surface and returns the reflection in ENU.
    RiverRay river(x=x,y=z,clock_s=clock_s,range_m=range_m,dxX=dxX,dxY=dxZ,dyX=dyX,dyY=dyZ,
      rayX=-footprint.viewE,rayY=-footprint.viewU,rayZ=footprint.viewN);
    EarthOptics.SkyDirection ray(x=river.east,y=river.north,z=river.up);
  equation
    east=ray.east;
    north=ray.north;
    up=ray.up;
    cosine=east*sunE+north*sunN+up*sunUp;
    viewCos=river.viewCos;
    ripple=river.ripple;
  end RiverView;

  model SurveyWaterView "Wind-driven facets and Snell's window over a bounded water survey"
    extends ReflectingSurface;
    input Real windE(unit="m/s"),windN(unit="m/s");
    output Real fresnel,eyeUp;
  protected
    WaterView.WaterReflection ray(east=point.east,north=point.north,clock_s=clock_s,
      currentE=0,currentN=0,bend=0,shelter=0,
      windE=windE,windN=windN,range_m=range_m,deDx=dxX,dnDx=-dxZ,deDy=dyX,dnDy=-dyZ,
      slopeE=0,slopeN=0,wakeE=0,wakeN=0,viewE=footprint.viewE,viewN=footprint.viewN,
      viewU=footprint.viewU,sunE=sunE,sunN=sunN,sunU=sunUp);
  equation
    east=ray.rayE;
    north=ray.rayN;
    up=ray.rayU;
    cosine=ray.cosine;
    fresnel=ray.fresnel;
    eyeUp=footprint.viewU;
  end SurveyWaterView;

  model RiverTint "Sky, reflected sun and distance haze above inland water"
    input Real skyR,skyG,skyB,cloudR,cloudG,cloudB,cloudCover;
    input Real sunUp,sunCos,viewCos,ripple,range_m,mistR,mistG,mistB;
    output Real red,green,blue,opacity;
  protected
    Ramp sun(value=sunUp,lower=-.09,upper=.3);
    Ramp haze(value=range_m,lower=1200,upper=12500);
    Real glint,fresnel,water,clearSky;
  equation
    clearSky=1-cloudCover;
    fresnel=.115+.85*max(0,1-viewCos)^4;
    water=(.03+sun.fraction)*(1-fresnel);
    glint=sun.fraction*max(0,sunCos)^(210+690*ripple)*(.42+1.38*ripple)*clearSky;
    red=(1-haze.fraction)*(.021*water+fresnel*(cloudR+clearSky*skyR)+glint)+haze.fraction*mistR;
    green=(1-haze.fraction)*(.052*water+fresnel*(cloudG+clearSky*skyG)+.87*glint)+haze.fraction*mistG;
    blue=(1-haze.fraction)*(.064*water+fresnel*(cloudB+clearSky*skyB)+.69*glint)+haze.fraction*mistB;
    opacity=1;
  end RiverTint;

  constant Real sweepMs=600 "Time for a reveal front to traverse one model";
  constant Real delayMs=300 "Lag of the solid material behind the wire front";

  model RevealClock "Reversible equipment scan without a discontinuity at a direction change"
    input Real elapsedMs,offsetMs,removing;
    output Real durationMs,midpoint,playheadMs,seconds,finished;
  equation
    durationMs=sweepMs+delayMs;
    midpoint=durationMs/2000;
    playheadMs=noEvent(if removing>0 then offsetMs-elapsedMs else offsetMs+elapsedMs);
    seconds=playheadMs/1000;
    finished=noEvent(if removing>0 then (if playheadMs<=0 then 1 else 0)
      else (if playheadMs>=durationMs then 1 else 0));
  end RevealClock;

  model RevealSpan "Moving world-space planes enclosing the wire and solid parts"
    input Real low,high,initialOrigin,origin,seconds;
    output Real height,wireTop,solidTop,wireBottom;
  protected
    Real bottom,span,wirePhase,solidPhase;
  equation
    height=max(0.01,high-low);
    bottom=origin+(low-initialOrigin)-0.01*height;
    span=1.02*height;
    wirePhase=min(1,max(0,seconds/(sweepMs/1000)));
    solidPhase=min(1,max(0,(seconds-delayMs/1000)/(sweepMs/1000)));
    wireTop=bottom+span*(1-(1-wirePhase)^2);
    solidTop=bottom+span*(1-(1-solidPhase)^2);
    wireBottom=-solidTop;
  end RevealSpan;

  model RevealWire "Pulsing scan bands on the leading wire surface"
    input Real level,upper,lower,height,seconds;
    output Real red,green,blue,alpha;
  protected
    Ramp fade(value=(upper-level)/height,lower=0.006,upper=0.09);
    Real band,bands,pulse;
  equation
    band=1-fade.fraction;
    bands=0.5+0.5*cos((level-lower)/height*246+seconds*13);
    pulse=0.88+0.12*sin(seconds*61);
    red=(0.64+0.36*bands)*pulse;
    green=(0.046+(0.90-0.046)*band)*red;
    blue=(0.002+(0.37-0.002)*band)*red;
    alpha=0.74+0.26*band;
  end RevealWire;

  model RevealSurface "Trailing luminous edge on the newly exposed material"
    input Real level,lower,height,r,g,b;
    output Real red,green,blue;
  protected
    Ramp fade(value=(lower-level)/height,lower=0,upper=0.023);
  equation
    red=r+(1-fade.fraction);
    green=g+0.37*(1-fade.fraction);
    blue=b+0.028*(1-fade.fraction);
  end RevealSurface;
  annotation(Documentation(info="<html>
<p><code>ReflectionRay</code> takes a unit eye-to-point direction and a unit normal. A
direction along the normal reverses, while one tangent to the surface stays unchanged.</p>
</html>"));
end SurfaceDetail;
