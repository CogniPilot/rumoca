within Rumoca.Rendering;
package SeaLight "Wind facets, coastal water and the visible air-water interface"
  model FacetFootprint "Resolve wind ripples only where an above-water ray meets the open sea"
    input Real eyeE,eyeN,pointE,pointN,rayUp,angularPixel,eyeDepth,placed,windDetail,mirror;
    output Real sampleFacets,range_m,width,reflectLight,shaftRange;
  equation
    sampleFacets=noEvent(if placed<=0 and rayUp<-.015 and eyeDepth<=0 and windDetail>0 then 1 else 0);
    range_m=sqrt((pointE-eyeE)^2+(pointN-eyeN)^2);
    width=angularPixel*range_m/max(.20,-rayUp);
    reflectLight=noEvent(if eyeDepth<=0 and (windDetail>0 or mirror>0) then 1 else 0);
    shaftRange=34;
  end FacetFootprint;

  model FacetBand "Advection in the wind frame and the spatial filters of two ripple bands"
    input Real east,north,windE,windN,speed,clock_s,pixel,range_m;
    output Real fine,coarse,fineX,fineY,fineZ,crossX,crossY,crossZ,
      longX,longY,longZ,shortX,shortY,shortZ;
  protected
    SurfaceDetail.Ramp wind(value=speed,lower=2,upper=12);
    SurfaceDetail.Ramp distanceFade(value=range_m,lower=90,upper=300);
    SurfaceDetail.Ramp fineFade(value=pixel,lower=.047,upper=.27);
    SurfaceDetail.Ramp coarseFade(value=pixel,lower=.18,upper=1.25);
    Real weight,x,y;
  equation
    x=east*windE+north*windN-.39*clock_s;
    y=north*windE-east*windN-.08*clock_s;
    weight=wind.fraction*(1-distanceFade.fraction);
    fine=.61*(1-fineFade.fraction)*weight;
    coarse=.34*(1-coarseFade.fraction)*weight;
    fineX=6.9*x;
    fineY=1.8*y;
    fineZ=8.5;
    crossX=4.2*x;
    crossY=3.5*y;
    crossZ=21.3;
    longX=1.7*x;
    longY=.8*y;
    longZ=4;
    shortX=1.1*x;
    shortY=2.2*y;
    shortZ=13.6;
  end FacetBand;

  model FacetSlope "Combine filtered streaks and ripples in east and north coordinates"
    input Real fine,coarse,u,v,r,s,windE,windN;
    output Real slopeE,slopeN;
  protected
    Real along,across;
  equation
    along=fine*(u-.5)+coarse*(r-.5);
    across=fine*(v-.5)+coarse*(s-.5);
    slopeE=along*windE-across*windN;
    slopeN=along*windN+across*windE;
  end FacetSlope;

  model ShoalSamples "Bottom grain, shelf variation and time-varying wash in shallow water"
    input Real east,north,depth,clock_s;
    output Real visible,grainX,grainY,grainZ,shelfX,shelfY,shelfZ,washX,washY,washZ;
  equation
    visible=noEvent(if depth>7 then 0 else 1);
    grainX=.93*east;
    grainY=.93*north;
    grainZ=19.2;
    shelfX=.23*east;
    shelfY=.23*north;
    shelfZ=27.6;
    washX=3*east;
    washY=3*north;
    washZ=3+.54*clock_s;
  end ShoalSamples;

  model Shallows "Color of the bottom seen through shallow water and the breaking fringe"
    input Real r,g,b,depth,fresnel,range_m,sunUp,grain,shelf,wash;
    output Real red,green,blue;
  protected
    SurfaceDetail.Ramp bottom(value=shelf+.30*(grain-.5),lower=.30,upper=.73);
    SurfaceDetail.Ramp attenuation(value=depth,lower=.08,upper=4.8);
    SurfaceDetail.Ramp day(value=sunUp,lower=-.10,upper=.18);
    SurfaceDetail.Ramp fade(value=range_m,lower=70,upper=180);
    SurfaceDetail.Ramp froth(value=grain+.40*wash,lower=.35,upper=.74);
    SurfaceDetail.Ramp shore(value=depth,lower=-.04,upper=.11);
    SurfaceDetail.Ramp sea(value=depth,lower=.12,upper=.58);
    Real clarity,shoal,foam,base,bed;
  equation
    clarity=day.fraction*(1-fade.fraction);
    shoal=(1-attenuation.fraction)*(1-fresnel)*clarity*.72;
    foam=froth.fraction*shore.fraction*(1-sea.fraction)*clarity*.57;
    base=(1-shoal)*(1-foam);
    bed=shoal*(.94+.12*grain)*(1-foam);
    red=base*r+bed*(.20+.23*bottom.fraction)+foam*.78;
    green=base*g+bed*(.55+.18*bottom.fraction)+foam*.88;
    blue=base*b+bed*(.51+.15*bottom.fraction)+foam*.89;
  end Shallows;

  model SternCoordinates "Sample the existing world-space foam field after advection"
    input Real pointE,pointN,driftE,driftN,clock_s,originE,originN,scaleE,scaleN;
    output Real u,v,bubbleX,bubbleY,bubbleZ;
  protected
    Real east,north;
  equation
    east=pointE-driftE;
    north=pointN-driftN;
    u=(east-originE+.16*sin(north*2.6+.8*clock_s))*scaleE;
    v=(north-originN+.16*sin(east*2.6-.6*clock_s))*scaleN;
    bubbleX=1.75*east;
    bubbleY=1.75*north;
    bubbleZ=4.1;
  end SternCoordinates;

  model CrestSample "Flecks on the wind-facing side of a breaking wave"
    input Real east,north,clock_s,slopeE,slopeN,windE,windN;
    output Real x,y,z,slope;
  equation
    x=.65*east;
    y=.65*north;
    z=.47*clock_s;
    slope=-(slopeE*windE+slopeN*windN);
  end CrestSample;

  model CrestCoverage "Combine a released wake and breaking wind waves"
    input Real field,bubbles,speed,slope,height,flecks;
    output Real cover;
  protected
    SurfaceDetail.Ramp foam(value=field,lower=.015,upper=.65);
    SurfaceDetail.Ramp wind(value=speed,lower=6.5,upper=12);
    SurfaceDetail.Ramp crest(value=slope,lower=.11,upper=.32);
    SurfaceDetail.Ramp head(value=height,lower=.045,upper=.31);
    SurfaceDetail.Ramp spray(value=flecks,lower=.30,upper=.68);
  equation
    cover=min(1,max(foam.fraction*(.35+.65*bubbles),
      wind.fraction*crest.fraction*head.fraction*spray.fraction));
  end CrestCoverage;

  model SeaNormal "Local interface orientation and incidence relative to the upward normal"
    input Real slopeE,slopeN,rayE,rayN,rayUp;
    output Real east,north,up,cosine;
  equation
    up=1/sqrt(1+slopeE^2+slopeN^2);
    east=-slopeE*up;
    north=-slopeN*up;
    cosine=-(east*rayE+north*rayN+up*rayUp);
  end SeaNormal;

  model SeaReflection "Reflected sky ray, level horizon direction and lunar alignment"
    input Real rayE,rayN,rayUp,normalE,normalN,normalUp,cosine,slopeE,slopeN,sunE,sunN,sunUp;
    output Real east,north,up,skyUp,steepness,moonCos,horizonE,horizonN;
  protected
    Real lengthXY;
  equation
    east=rayE+2*cosine*normalE;
    north=rayN+2*cosine*normalN;
    up=rayUp+2*cosine*normalUp;
    skyUp=max(0,up);
    steepness=sqrt(slopeE^2+slopeN^2);
    moonCos=-(east*sunE+north*sunN+up*sunUp);
    lengthXY=max(1e-12,sqrt((rayE+.0001)^2+(rayN+.0001)^2));
    horizonE=(rayE+.0001)/lengthXY;
    horizonN=(rayN+.0001)/lengthXY;
  end SeaReflection;

  model MirrorProbe "Offset the tide plane by the difference between flat and local reflections"
    input Real pointE,pointN,tide,rayE,rayN,rayUp,reflectedE,reflectedN,reflectedUp,
      range_m,sceneWeight,enabled;
    output Real east,north,up,visible;
  protected
    Real reach;
  equation
    reach=min(1,max(.2,.065*range_m));
    east=pointE-(rayE-reflectedE)*reach;
    north=pointN-(rayN-reflectedN)*reach;
    up=tide-(-rayUp-reflectedUp)*reach;
    visible=noEvent(if enabled>0 and sceneWeight>.004 then 1 else 0);
  end MirrorProbe;

  model MirrorPixel "Fade coherent reflections to the sky at the edge of the mirror capture"
    input Real clipX,clipY,clipW,sceneWeight;
    output Real u,v,opacity;
  protected
    Real w,edgeDistance;
    SurfaceDetail.Ramp border(value=edgeDistance,lower=0,upper=.028);
  equation
    w=noEvent(if clipW>0 then clipW else 1);
    u=.5+.5*(clipX/w);
    v=.5-.5*(clipY/w);
    edgeDistance=min(min(u,v),min(1-u,1-v));
    opacity=sceneWeight*noEvent(if clipW>0 then border.fraction else 0);
  end MirrorPixel;

  model BentRay "Snell ray on either side of the surface with total internal reflection"
    input Real rayE,rayN,rayUp,normalE,normalN,normalUp,cosine,eyeDepth;
    output Real east,north,up,side,eta,incident,transmitted,visible;
  protected
    constant Real index=1.333;
    Real facing,discriminant,along;
  equation
    side=noEvent(if eyeDepth>0 then -1 else 1);
    eta=noEvent(if eyeDepth>0 then index else 1/index);
    facing=side*cosine;
    discriminant=1-eta^2*(1-facing^2);
    along=(eta*facing-sqrt(max(0,discriminant)))*side;
    east=eta*rayE+along*normalE;
    north=eta*rayN+along*normalN;
    up=eta*rayUp+along*normalUp;
    incident=max(0,facing);
    transmitted=max(0,-side*(east*normalE+north*normalN+up*normalUp));
    visible=noEvent(if discriminant>=0 and east^2+north^2+up^2>=.001 then 1 else 0);
  end BentRay;

  model TransmissionHit "Reject foreground hits and geometry on the wrong side of the water"
    input Real hitE,hitN,hitUp,surfaceE,surfaceN,surfaceUp,rayE,rayN,rayUp,side;
    output Real path;
  protected
    Real distance_m;
  equation
    distance_m=(hitE-surfaceE)*rayE+(hitN-surfaceN)*rayN+(hitUp-surfaceUp)*rayUp;
    path=noEvent(if distance_m>0 and side*(surfaceUp-hitUp)>=-.11 then distance_m else 0);
  end TransmissionHit;

  model TransmissionProbe "Estimate the depth of the displaced image without crossing the horizon"
    input Real surfaceE,surfaceN,surfaceUp,bentE,bentN,bentUp,coverage,distance_m,depth;
    output Real east,north,up,path;
  protected
    Real travel;
  equation
    path=noEvent(if coverage>0 then distance_m else min(3,max(.22,depth)));
    travel=min(10,path);
    east=surfaceE+travel*bentE;
    north=surfaceN+travel*bentN;
    up=surfaceUp+travel*bentUp;
  end TransmissionProbe;

  model TransmissionFootprint "Four half-texel offsets around the projected refracted ray"
    input Real clipX,clipY,clipW,width,height;
    output Real u0,v0,u1,v1;
  protected
    Real u,v,du,dv;
  equation
    u=.5+.5*clipX/max(.001,clipW);
    v=.5-.5*clipY/max(.001,clipW);
    du=.5/width;
    dv=.5/height;
    u0=u-du;
    v0=v-dv;
    u1=u+du;
    v1=v+dv;
  end TransmissionFootprint;

  model Refraction "Unpolarized Fresnel transmission with coverage from four displaced samples"
    input Real eta,incident,transmitted,path,eyeDepth;
    input Real ar,ag,ab,aa,br,bg,bb,ba,cr,cg,cb,ca,dr,dg,db,da;
    input Real straightR,straightG,straightB,straightA;
    output Real red,green,blue,opacity;
  protected
    Real perpendicular,parallelWeight,fresnel,visibility,gain,coverage;
  equation
    perpendicular=(eta*incident-transmitted)/max(.001,eta*incident+transmitted);
    parallelWeight=(incident-eta*transmitted)/max(.001,incident+eta*transmitted);
    fresnel=min(1,.5*(perpendicular^2+parallelWeight^2));
    visibility=noEvent(if eyeDepth>0 then exp(-.045*eyeDepth) else exp(-.095*path));
    gain=(1-fresnel)*visibility*.85;
    coverage=.25*(aa+ba+ca+da);
    red=gain*(.25*(ar+br+cr+dr)+straightR*(1-coverage));
    green=gain*(.25*(ag+bg+cg+dg)+straightG*(1-coverage));
    blue=gain*(.25*(ab+bb+cb+db)+straightB*(1-coverage));
    opacity=gain*(coverage+straightA*(1-coverage));
  end Refraction;

  model Radiance "Replace clear-sky reflection with the cloud layer, scene and lunar glint"
    input Real r,g,b,clearR,clearG,clearB,skyR,skyG,skyB,mirrorR,mirrorG,mirrorB,coverage,
      fresnel,sunUp,moon,moonCos,range_m,horizonR,horizonG,horizonB;
    output Real red,green,blue;
  protected
    SurfaceDetail.Ramp day(value=sunUp,lower=-.12,upper=.09);
    SurfaceDetail.Ramp sun(value=sunUp,lower=-.065,upper=.69);
    Real haze,glint,bodyR,bodyG,bodyB,daylight,solar;
  equation
    daylight=day.fraction;
    solar=sun.fraction;
    glint=.44*max(0,moonCos)^110*moon*(1-daylight);
    haze=(1-exp(-range_m/285))*(1-daylight);
    bodyR=max(0,r-clearR*fresnel)*((.08+.29*daylight)*(1-solar)+solar);
    bodyG=max(0,g-clearG*fresnel)*((.11+.31*daylight)*(1-solar)+solar);
    bodyB=max(0,b-clearB*fresnel)*((.17+.33*daylight)*(1-solar)+solar);
    red=max(0,min(1,(1-haze)*(bodyR+(mirrorR+(1-coverage)*skyR)*fresnel+.55*glint)+haze*horizonR));
    green=max(0,min(1,(1-haze)*(bodyG+(mirrorG+(1-coverage)*skyG)*fresnel+.70*glint)+haze*horizonG));
    blue=max(0,min(1,(1-haze)*(bodyB+(mirrorB+(1-coverage)*skyB)*fresnel+.98*glint)+haze*horizonB));
  end Radiance;

  model VisibleWater "Composite wind foam, transmitted geometry and surface bubbles"
    input Real r,g,b,sunUp,foam,wetR,wetG,wetB,opacity,bubbleR,bubbleG,bubbleB,coverage;
    output Real red,green,blue;
  protected
    SurfaceDetail.Ramp day(value=sunUp,lower=-.10,upper=.23);
    Real layer,base,crest;
  equation
    layer=(1-opacity)*(1-coverage);
    base=layer*(1-foam);
    crest=layer*foam*(.22+.78*day.fraction);
    red=r*base+.79*crest+wetR*(1-coverage)+max(0,bubbleR)^(1/2.2)*coverage;
    green=g*base+.87*crest+wetG*(1-coverage)+max(0,bubbleG)^(1/2.2)*coverage;
    blue=b*base+.91*crest+wetB*(1-coverage)+max(0,bubbleB)^(1/2.2)*coverage;
  end VisibleWater;
  annotation(Documentation(info="<html>
<p><code>FacetFootprint</code> estimates the width covered by a pixel from horizontal range,
angular pixel size and ray slope. At the same slope, doubling the range doubles the footprint
used for ripple detail.</p>
</html>"));
end SeaLight;
