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

  model TextureNoise "Value noise over the horizontal texture plane"
    input Real x,y;
    output Real amplitude;
  protected
    ValueNoise field(x=x,y=y,phaseX=127.1,phaseY=311.7,gain=43758.54);
  equation
    amplitude=field.amplitude;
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

  model PavementGrain "Aggregate at centimetre scale over a baked surface"
    input Real x,y,pixel;
    output Real grain,baked;
  protected
    Real i,j,a,b,c,u,v,w,offset,seed;
    Ramp footprint(value=pixel,lower=.006,upper=.024);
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
    baked=1+.20*grain*(1-footprint.fraction);
  end PavementGrain;

  model PavementFissures "Signed fields for the primary and branching repairs"
    input Real x,y;
    output Real fracture,fork;
  protected
    TextureNoise bendX(x=.84*x,y=.84*y);
    TextureNoise bendY(x=.73*x+23,y=.73*y+23);
    TextureNoise warp(x=4.7*x,y=4.7*y);
    Real qx,qy;
    TextureNoise main(x=.31*qx,y=.31*qy);
    TextureNoise secondary(x=.81*qx+17,y=.81*qy+17);
  equation
    qx=x+.24*(bendX.amplitude-.5)+.043*(warp.amplitude-.5);
    qy=y+.24*(bendY.amplitude-.5)+.043*(warp.amplitude-.5);
    fracture=main.amplitude-.48;
    fork=secondary.amplitude-.5;
  end PavementFissures;

  model PavementTint "Resolve sealant and aggregate over a pixel footprint"
    input Real x,y,pixel,grain,fracture,fork,fractureWidth,forkWidth;
    output Real gain;
  protected
    TextureCloud wear(x=.12*x,y=.12*y);
    TextureNoise aggregate(x=33*x,y=33*y);
    TextureNoise breadth(x=2.7*x,y=2.7*y);
    TextureNoise repairs(x=.12*x+9,y=.12*y+9);
    Real width,aa,branch,split,speckle;
    Ramp seam(value=abs(fracture),lower=max(0,width-aa),upper=width+aa);
    Ramp edge(value=abs(fork),lower=.001,upper=.006+forkWidth);
    Ramp nearby(value=abs(fracture),lower=0,upper=.10);
    Ramp patches(value=repairs.amplitude,lower=.36,upper=.62);
    Ramp footprint(value=pixel,lower=.014,upper=.085);
  equation
    width=.0018+.003*breadth.amplitude;
    aa=max(.0005,fractureWidth*.55);
    branch=(1-edge.fraction)*(1-nearby.fraction);
    split=max(1-seam.fraction,.64*branch)*min(1,width/aa)*patches.fraction;
    speckle=.50*grain+.28*(aggregate.amplitude-.5);
    gain=.81+.28*(wear.amplitude-.5)+speckle*(1-footprint.fraction)-.48*split;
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
end SurfaceDetail;
