// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package OceanFinish "Radiance and coverage of the observed water surface"
  import Rumoca.Rendering.SurfaceDetail.Ramp;

  constant Real portRadius=.168 "Reference radius of the pressure housing window in metres";
  constant Real opaquePath=32 "Water path beyond which transmitted radiance vanishes";

  model MeshWeight "Fade local displacement at the edge of the water mesh"
    input Real xOffset,yOffset;
    output Real weight;
  protected
    Ramp edge(value=max(abs(xOffset),abs(yOffset)),lower=420,upper=550);
  equation
    weight=1-edge.fraction;
  end MeshWeight;

  model BreakerTilt "Bound the slope of a near-vertical spilling face"
    input Real nx,ny,nz;
    output Real east,north;
  protected
    Real scale;
  equation
    scale=noEvent(if nz>0 then 1 else if nz<0 then -1 else 0)/max(1e-9,abs(nz));
    east=min(1.2,max(-1.2,nx*scale));
    north=min(1.2,max(-1.2,ny*scale));
  end BreakerTilt;

  model WindStreak "Wind-aligned ridges travel across the longer facets"
    input Real along,across,referenceWind,seconds,scale,fade,exposure,lull;
    output Real u,v,amplitude;
  equation
    u=(along-.032*referenceWind*seconds)*15;
    v=across*3.7;
    amplitude=scale*fade*exposure*(1-.42*lull);
  end WindStreak;

  model WrinkleTap "Perturb a wind streak with the resolved facet gradient"
    input Real u,v,amplitude,along,across;
    output Real x,y,dx,dy;
  equation
    dx=along*amplitude;
    dy=across*amplitude;
    x=u+3*dx;
    y=v+3*dy;
  end WrinkleTap;

  model FoamTravel "Advect residual bubbles through the ambient current"
    input Real east,north,driftE,driftN,clock;
    output Real x,y,u,v;
  equation
    x=east-driftE;
    y=north-driftN;
    u=.26*x-.18*y+.17*clock;
    v=.18*x+.26*y-.12*clock;
  end FoamTravel;

  model FoamSwirl "Distort the residual film in world coordinates before sampling its texture"
    input Real x,y,swirlX,swirlY,slopeE,slopeN,detail;
    output Real east,north,u,v;
  equation
    east=x+detail*(.63*swirlX+.24*slopeE);
    north=y+detail*(.63*swirlY+.24*slopeN);
    u=.18*east+.11*north;
    v=-.11*east+.18*north;
  end FoamSwirl;

  model CrossTap "Oblique short waves in advected wind coordinates"
    input Real along,across,clock;
    output Real u,v;
  protected
    Real x,y;
  equation
    x=along-.64*clock;
    y=across-.08*clock;
    u=1.34*(.87*x-.49*y);
    v=1.06*(.49*x+.87*y);
  end CrossTap;

  model RippleSlope "Suppress unresolved capillary waves at the pixel footprint"
    input Real footprint,chop,fade,scale,facetU,facetV,wrinkleU,wrinkleV;
    output Real along,across;
  protected
    Ramp blur(value=footprint,lower=.32,upper=1.3);
    Real weight;
  equation
    weight=(1-blur.fraction)*chop*fade*scale;
    along=(1+2.35*chop)*(facetU+.087*wrinkleU*weight);
    across=(1+2.35*chop)*(facetV+.048*wrinkleV*weight);
  end RippleSlope;

  model CapWindow "Taper finite whitecap history into the surrounding sea"
    input Real radius;
    output Real weight;
  protected
    Ramp edge(value=radius,lower=.36,upper=.49);
  equation
    weight=1-edge.fraction;
  end CapWindow;

  model CapSample "Reject the residual two-count floor of advected eight-bit coverage"
    input Real lip,trail,east,north,weight,lull,chop;
    output Real fresh,residue,eastSlope,northSlope,tilt;
  protected
    Ramp breaking(value=lip,lower=2/255,upper=6/255);
    Ramp oldFoam(value=trail,lower=2/255,upper=6/255);
  equation
    fresh=lip*breaking.fraction*weight;
    residue=trail*oldFoam.fraction*weight;
    eastSlope=weight*(east-128/255);
    northSlope=weight*(north-128/255);
    tilt=(1-.68*lull)*(1+.65*chop);
  end CapSample;

  model CrossChop "Cross the wind ridges until their spacing falls below a pixel"
    input Real footprint,range_m,chop,scale,rippleU,rippleV;
    output Real along,across;
  protected
    Ramp blur(value=footprint,lower=.27,upper=.83);
    Ramp distanceWeight(value=range_m,lower=10,upper=42);
    Real amplitude;
  equation
    amplitude=(.4+.6*distanceWeight.fraction)*(1-blur.fraction)*chop*scale;
    along=.24*amplitude*rippleU;
    across=.23*amplitude*rippleV;
  end CrossChop;

  model RollingFace "Blend the measured slope into the overturning section of a crest"
    input Real u,windStrength,windSea,eastSlope,northSlope;
    output Real turn,east,north;
  protected
    Ramp startFace(value=u,lower=.14,upper=.40);
    Ramp endFace(value=u,lower=.65,upper=.86);
    Ramp breaking(value=windStrength,lower=.04,upper=.51);
  equation
    turn=startFace.fraction*(1-endFace.fraction)*noEvent(if windSea>0 then breaking.fraction else 1);
    east=-.15*eastSlope;
    north=-.15*northSlope;
  end RollingFace;

  model SkyProbe "Sky cone over the unresolved part of the observed footprint"
    input Real refZ,spread,roughSea,chop,incidence,roughness;
    output Real height,broadening,cosine;
  equation
    height=max(0,refZ)+.46*spread*roughSea;
    broadening=(.15+.55*chop)*spread;
    cosine=min(1,sqrt(min(1,max(0,incidence))^2+roughness^2));
  end SkyProbe;

  model SkyLevel "Choose the reflection mip from the direction footprint before azimuth wrapping"
    input Real resolution,footprint,broadening;
    output Real level;
  equation
    level=log(max(1,.22*resolution*(footprint+broadening)))/log(2);
  end SkyLevel;

  model SkyReturn "Mix direct and diffuse radiance behind the wave silhouette"
    input Real wr,wg,wb,sr,sg,sb,dr,dg,db,roughSea,visibility;
    output Real red,green,blue;
  protected
    Real diffuse,base;
  equation
    diffuse=.32*roughSea;
    base=.65*(1-visibility);
    red=base*wr+visibility*((1-diffuse)*sr+diffuse*dr);
    green=base*wg+visibility*((1-diffuse)*sg+diffuse*dg);
    blue=base*wb+visibility*((1-diffuse)*sb+diffuse*db);
  end SkyReturn;

  model SunShadow "Shadow tint of the water column and surface foam"
    input Real r,g,b,day,storm,directSun;
    output Real red,green,blue,shade;
  equation
    shade=day*(1-storm)*(1-directSun);
    red=r*(1-.65*shade);
    green=g*(1-.52*shade);
    blue=b*(1-.41*shade);
  end SunShadow;

  model Horizon "Beyond the detailed mesh, return the sky or the deep-water limit"
    input Real sunHeight,range_m;
    output Real day,detailed,red,green,blue;
  protected
    Ramp light(value=sunHeight,lower=-.12,upper=.22);
    Real intensity;
  equation
    day=light.fraction;
    detailed=noEvent(if range_m<=540 then 1 else 0);
    intensity=.22+.78*day;
    red=.013*intensity;
    green=.105*intensity;
    blue=.145*intensity;
  end Horizon;

  model Wind "Resolve recent gusts and the slower response of the short waves"
    input Real wind,referenceWind,active,air0,air1,wave0,wave1,blend,windRange,exposure,range_m;
    output Real ripple,chop,puff,lull,fade,breakingWind,roughSea,distant;
  protected
    OceanMesh.WindSample field(air0=air0,air1=air1,wave0=wave0,wave1=wave1,blend=blend,windRange=windRange);
    Real delta;
    Ramp rough(value=ripple,lower=3.5,upper=13);
    Ramp gust(value=delta,lower=.015,upper=.18);
    Ramp sheltered(value=-delta,lower=.035,upper=.17);
    Ramp farField(value=range_m,lower=16,upper=110);
    Ramp breaking(value=breakingWind,lower=3,upper=13);
    Ramp haze(value=range_m,lower=24,upper=98);
  equation
    ripple=(wind+(field.wave-wind)*active)*exposure;
    chop=rough.fraction;
    delta=(.65*field.current+.35*ripple-referenceWind)/max(3,referenceWind);
    puff=gust.fraction*active;
    lull=sheltered.fraction*active;
    fade=1-farField.fraction;
    breakingWind=wind+(field.current-wind)*active;
    roughSea=breaking.fraction;
    distant=haze.fraction;
  end Wind;

  model CaptureDepth "Forward distance from a near-zero to far-one perspective depth sample"
    input Real depth,nearPlane,farPlane;
    output Real distance_m;
  equation
    distance_m=nearPlane*farPlane/(farPlane-depth*(farPlane-nearPlane));
  end CaptureDepth;

  model CaptureRay "Project a ray in the capture camera, preserving the unclipped footprint"
    input Real originX,originY,originW,stepX,stepY,stepW,travel;
    output Real u,v,w,inside,sampleU,sampleV;
  equation
    w=originW+travel*stepW;
    u=.5*(originX+travel*stepX)/max(.001,w)+.5;
    v=.5*(originY+travel*stepY)/max(.001,w)+.5;
    inside=noEvent(if w>.001 and min(u,v)>0 and max(u,v)<1 then 1 else 0);
    sampleU=min(.999,max(.001,u));
    sampleV=min(.999,max(.001,v));
  end CaptureRay;

  model CaptureClip "Lift texture coordinates and a depth sample to homogeneous clip space"
    input Real u,v,depth;
    output Real x,y,z,w;
  equation
    x=2*u-1;
    y=2*v-1;
    z=2*depth-1;
    w=1;
  end CaptureClip;

  model CaptureRange "Distance and elevation of the camera that observed the seabed"
    input Real eyeE,eyeN,eyeU,east,north,up;
    output Real distance_m,vertical;
  equation
    distance_m=sqrt((eyeE-east)^2+(eyeN-north)^2+(eyeU-up)^2);
    vertical=(eyeU-up)/max(1e-8,distance_m);
  end CaptureRange;

  model CaptureAxis "Texel centres and weights for a linear pair or broadened quadratic triplet"
    input Real coordinate,sizePx,strength,wide;
    output Real tap0,tap1,tap2,weight0,weight1,weight2;
  protected
    Real pixel,centre;
    TransmissionKernel kernel(offset=pixel-centre,strength=strength);
  equation
    pixel=coordinate*sizePx-.5;
    centre=noEvent(floor(pixel+.5*wide));
    tap0=(centre-wide+.5)/sizePx;
    tap1=(centre-wide+1.5)/sizePx;
    tap2=(centre-wide+2.5)/sizePx;
    weight0=noEvent(if wide>0 then kernel.before else kernel.centre);
    weight1=noEvent(if wide>0 then kernel.centre else kernel.after);
    weight2=wide*kernel.after;
  end CaptureAxis;

  model CaptureLine "Filter premultiplied radiance after testing the depth of each texel"
    input Real aR,aG,aB,aCoverage,bR,bG,bB,bCoverage,cR,cG,cB,cCoverage;
    input Real weight0,weight1,weight2;
    output Real red,green,blue,coverage;
  equation
    red=weight0*aR+weight1*bR+weight2*cR;
    green=weight0*aG+weight1*bG+weight2*cG;
    blue=weight0*aB+weight1*bB+weight2*cB;
    coverage=weight0*aCoverage+weight1*bCoverage+weight2*cCoverage;
  end CaptureLine;

  model Scattering "Unresolved slopes obscure submerged objects at grazing angles"
    input Real path,variance,vertical;
    output Real opticalDepth;
  protected
    Real grazing;
    Ramp steep(value=abs(vertical),lower=.12,upper=.75);
    Ramp deep(value=path,lower=.5,upper=6);
    Ramp onset(value=path,lower=.12,upper=1.25-.57*grazing);
  equation
    grazing=1-steep.fraction;
    opticalDepth=variance*(min(9,path)*(.55+2.95*deep.fraction)+(3.2+3*grazing)*onset.fraction);
  end Scattering;

  model Transmission "Beer-Lambert weights through water and surface bubbles"
    input Real path,thickness,extinction,scatter,coverage;
    output Real red,green,blue;
  protected
    Real depth,scale;
    Ramp limit(value=path,lower=16,upper=opaquePath);
  equation
    depth=extinction*min(path,thickness)+scatter;
    scale=coverage*(1-limit.fraction);
    red=scale*exp(-.22*path-depth);
    green=scale*exp(-.085*path-depth);
    blue=scale*exp(-.055*path-depth);
  end Transmission;

  model TransmissionTap "Contribution of a wet texel relative to the mean water radiance"
    input Real path,behind,extinction,thickness,scatter;
    input Real sampleR,sampleG,sampleB,waterR,waterG,waterB;
    output Real red,green,blue,coverage;
  protected
    Transmission light(path=path,coverage=behind,thickness=thickness,
      extinction=extinction,scatter=scatter);
  equation
    red=light.red*(sampleR-waterR);
    green=light.green*(sampleG-waterG);
    blue=light.blue*(sampleB-waterB);
    coverage=behind;
  end TransmissionTap;

  model MirrorProbe "Choose the reflected ray length and unresolved ripple blur at this distance"
    input Real range_m,chop,roughSea,subpixel,lull;
    output Real probe,blur;
  protected
    Ramp farField(value=range_m,lower=6,upper=20);
  equation
    probe=min(2,max(.2,.16*range_m));
    blur=2.8*chop+farField.fraction*(.65+1.4*roughSea*subpixel)*(1-.78*lull);
  end MirrorProbe;

  model MirrorPoint "Recover the world point and travel along the reflected ray"
    input Real depth,x,y,z,w,surfaceE,surfaceN,surfaceU,rayE,rayN,rayU;
    output Real east,north,up,travel,valid;
  protected
    Real scale;
  equation
    valid=noEvent(if depth<1 and abs(w)>.00001 then 1 else 0);
    scale=noEvent(if valid>0 then 1/w else 0);
    east=x*scale;
    north=y*scale;
    up=z*scale;
    travel=(east-surfaceE)*rayE+(north-surfaceN)*rayN+(up-surfaceU)*rayU;
  end MirrorPoint;

  model MirrorHit "Fade the depth correction at a hull silhouette to meet the original probe"
    input Real probe,travel,coverage;
    output Real distance_m;
  protected
    Ramp solid(value=coverage,lower=.15,upper=.99);
  equation
    distance_m=probe*(1-solid.fraction)+min(100,max(0,travel))*solid.fraction;
  end MirrorHit;

  model MirrorCoverage "Reject underwater hits and geometry behind the reflecting face"
    input Real up,level,travel,valid;
    output Real weight;
  protected
    Ramp dry(value=up-level,lower=-.015,upper=.015);
    Ramp visible(value=travel,lower=-.045,upper=-.005);
  equation
    // A resolved silhouette may carry coverage even when the depth sample misses.
    weight=noEvent(if valid>0 then dry.fraction*visible.fraction else 1);
  end MirrorCoverage;

  model MirrorFilter "Resolve silhouettes while each captured texel still has one useful depth"
    input Real u,v,w,footprint,chop;
    output Real visibility,filtered;
  protected
    Ramp edges(value=min(min(u,1-u),min(v,1-v)),lower=0,upper=.018);
    Ramp broad(value=footprint,lower=1,upper=2.5);
  equation
    visibility=noEvent(if w>=.001 then edges.fraction*(1-.90*chop) else 0);
    filtered=1-broad.fraction;
  end MirrorFilter;

  model MirrorTap "Scale premultiplied reflection colour and coverage together"
    input Real r,g,b,alpha,weight;
    output Real red,green,blue,coverage;
  protected
    Real gain;
  equation
    gain=noEvent(if alpha>.001 then weight else 0);
    red=r*gain;
    green=g*gain;
    blue=b*gain;
    coverage=alpha*gain;
  end MirrorTap;

  model MirrorFootprint "Project the pixel derivatives into the selected reflection mip level"
    input Real u,v,w,duDx,dvDx,duDy,dvDy,width,height,blur,chop,alpha;
    output Real visibility,filtered;
  protected
    Real pixels;
    MirrorFilter quality(u=u,v=v,w=w,footprint=pixels,chop=chop);
  equation
    pixels=max(max(abs(duDx),abs(duDy))*width,max(abs(dvDx),abs(dvDy))*height)*2^blur;
    visibility=quality.visibility;
    filtered=noEvent(if alpha>.001 and quality.filtered>.001 then quality.filtered else 0);
  end MirrorFootprint;

  model MirrorReturn "Combine depth-filtered geometry with the sky behind its silhouette"
    input Real r,g,b,alpha,edgeR,edgeG,edgeB,edgeAlpha,visibility,filtered,skyR,skyG,skyB;
    output Real red,green,blue;
  protected
    Real base,edge,clear;
  equation
    base=visibility*(1-filtered);
    edge=visibility*filtered;
    clear=1-base*alpha-edge*edgeAlpha;
    red=clear*skyR+base*r+edge*edgeR;
    green=clear*skyG+base*g+edge*edgeG;
    blue=clear*skyB+base*b+edge*edgeB;
  end MirrorReturn;

  model TransmissionSample "Keep each captured depth on its own side of the waterline"
    input Real hit,surface,rayScale,edgeWidth;
    output Real path,behind,visible;
  protected
    Real dz;
    Ramp waterline(value=dz,lower=-edgeWidth,upper=edgeWidth);
  equation
    dz=hit-surface;
    behind=waterline.fraction;
    path=max(0,dz*rayScale);
    visible=noEvent(if dz<=-edgeWidth or path>=opaquePath then 0 else 1);
  end TransmissionSample;

  model TransmissionKernel "Blend a linear pixel footprint into a quadratic B-spline on one axis"
    input Real offset,strength;
    output Real before,centre,after;
  equation
    before=(1-strength)*max(0,-offset)+strength*(.5*(.5-offset)*(.5-offset));
    after=(1-strength)*max(0,offset)+strength*(.5*(.5+offset)*(.5+offset));
    centre=1-before-after;
  end TransmissionKernel;

  model AirRay "Probe dry geometry through Snell's window, using a unit ray on a depth miss"
    input Real depth,hit,surface,direction;
    output Real probe,travel,visible;
  equation
    travel=(hit-surface)/max(.001,direction);
    probe=noEvent(if depth<.999999 then min(12,max(0,travel)) else 1);
    visible=noEvent(if depth<.999999 and travel>=0 then 1 else 0);
  end AirRay;

  model DrySurface "Feather the waterline of an object viewed from below"
    input Real height;
    output Real coverage;
  protected
    Ramp above(value=height,lower=-.012,upper=.012);
  equation
    coverage=above.fraction;
  end DrySurface;

  model BubbleLayer "Path length and extinction through the aerated surface skin"
    input Real active,residue,cosine;
    output Real extinction,thickness;
  equation
    extinction=1.6*active+.48*residue;
    thickness=.32/max(.22,abs(cosine));
  end BubbleLayer;

  model BottomPaths "Snell-corrected paths between the sun, the surveyed bed and the observer"
    input Real level,bed,sunUp,eyeUp,ior,extinction,thickness;
    output Real depth,viewPath,sunPath,bubbleDepth;
  protected
    SeaSample.Bed survey(level=level,bed=bed,inside=1);
    Real downCos,upCos;
  equation
    depth=max(0,survey.depth);
    downCos=sqrt(1-(1-sunUp*sunUp)/(ior*ior));
    upCos=sqrt(1-(1-eyeUp*eyeUp)/(ior*ior));
    viewPath=depth/upCos;
    sunPath=depth/downCos;
    bubbleDepth=extinction*min(viewPath,thickness);
  end BottomPaths;

  model RefractionPath "Trace on the undistorted capture before limiting the bend at a hull"
    input Real range_m,surface,straight,u,v;
    output Real scale,path,visibility;
  protected
    Ramp edges(value=min(min(u,1-u),min(v,1-v)),lower=0,upper=.025);
  equation
    scale=range_m/max(.01,surface);
    path=min(5,max(0,(straight-surface)*scale));
    visibility=noEvent(if surface>=.001 then edges.fraction else 0);
  end RefractionPath;

  model WetEdge "A surge washes shallow structures missing from the surveyed bed"
    input Real shore,surface,straight,path,crest,seconds;
    output Real coverage,drift;
  protected
    Ramp offshore(value=path,lower=.03,upper=.58);
    Ramp surge(value=crest,lower=-.16,upper=.24);
  equation
    coverage=noEvent(if straight>=surface then shore*(1-offshore.fraction)*(.08+.27*surge.fraction) else 0);
    drift=.12*seconds;
  end WetEdge;

  model WetSample "Advect lace along a submerged edge in the direction of the wind"
    input Real shore,surface,straight,path,east,north,up,tide,seconds,windE,windN;
    output Real x,y,coverage;
  protected
    WetEdge wet(shore=shore,surface=surface,straight=straight,path=path,crest=up-tide,seconds=seconds);
  equation
    x=east+wet.drift*windE;
    y=north+wet.drift*windN;
    coverage=wet.coverage;
  end WetSample;

  model RefractionSlope "Blend short ripples toward resolved hull displacement along deep paths"
    input Real slopeE,slopeN,resolvedE,resolvedN,path,platformLimit;
    output Real east,north,bend;
  protected
    Ramp deep(value=path,lower=.75,upper=5);
    Real weight;
  equation
    weight=.8*deep.fraction;
    east=slopeE*(1-weight)+resolvedE*weight;
    north=slopeN*(1-weight)+resolvedN*weight;
    bend=.60*platformLimit;
  end RefractionSlope;

  model RefractionBend "Change in the transmitted ray relative to a level air-water interface"
    input Real slopeE,slopeN,resolvedE,resolvedN,path,platformLimit,eyeE,eyeN,eyeU,ior;
    output Real east,north,up;
  protected
    RefractionSlope slope(slopeE=slopeE,slopeN=slopeN,resolvedE=resolvedE,resolvedN=resolvedN,
      path=path,platformLimit=platformLimit);
    Real nz,cosine,ratio,normal,level;
  equation
    nz=1/sqrt(1+slope.east^2+slope.north^2);
    cosine=nz*(eyeU-slope.east*eyeE-slope.north*eyeN);
    // The incident term is identical in both Snell rays and cancels.
    ratio=1/ior;
    normal=ratio*cosine-sqrt(max(0,1-ratio^2*(1-cosine^2)));
    level=ratio*eyeU-sqrt(max(0,1-ratio^2*(1-eyeU^2)));
    east=-slope.bend*normal*nz*slope.east;
    north=-slope.bend*normal*nz*slope.north;
    up=slope.bend*(normal*nz-level);
  end RefractionBend;

  model RefractionHit "A nearby hull shortens the path before the silhouette is sampled again"
    input Real hit,surface,rayScale,path,pixelDepth;
    output Real distance_m,edgeWidth;
  equation
    distance_m=min(path,max(0,(hit-surface)*rayScale));
    edgeWidth=max(.008,.5*pixelDepth);
  end RefractionHit;

  model RefillRequest "Skip straight-ray reconstruction when the bent footprint is covered"
    input Real coverage;
    output Real needed;
  equation
    needed=noEvent(if coverage<.995 then 1 else 0);
  end RefillRequest;

  model Refill "Replace missing coverage of a bent ray that landed on a dry hull"
    input Real straight,bent;
    output Real fraction;
  equation
    fraction=max(0,straight-bent)/max(.001,straight);
  end Refill;

  model CaptureBlend "Fresnel blend of reflection, water radiance and the refilled submerged image"
    input Real waterR,waterG,waterB,mirrorR,mirrorG,mirrorB,fresnel,visibility;
    input Real bentR,bentG,bentB,bentA,straightR,straightG,straightB,straightA;
    output Real red,green,blue;
  protected
    Refill fill(straight=straightA,bent=bentA);
  equation
    red=(1-fresnel)*(waterR+visibility*(bentR+straightR*fill.fraction))+fresnel*mirrorR;
    green=(1-fresnel)*(waterG+visibility*(bentG+straightG*fill.fraction))+fresnel*mirrorG;
    blue=(1-fresnel)*(waterB+visibility*(bentB+straightB*fill.fraction))+fresnel*mirrorB;
  end CaptureBlend;

  model LampGlare "A windward face scatters more of a cruiser searchlight"
    input Real slope;
    output Real factor;
  protected
    Ramp facing(value=slope,lower=-.14,upper=.14);
  equation
    factor=.70+.30*facing.fraction;
  end LampGlare;

  model Port "Exclude water from the front window and cylindrical pressure housing"
    input Real distanceSquared,radius,axial;
    output Real excluded;
  protected
    Real scale;
  equation
    scale=radius/portRadius;
    excluded=noEvent(if distanceSquared>1.25*scale*scale then 0 else
      if axial>=0 then (if distanceSquared<radius*radius then 1 else 0)
      else if axial>=-1.08*scale and distanceSquared-axial*axial<.17*.17*scale*scale then 1 else 0);
  end Port;

  model WhalerEdge "Intersect one flared section between its chine and gunwale"
    input Real z,xTop,yTop,zTop,xChine,yChine,zChine;
    output Real x,y,rail;
  protected
    Real t;
  equation
    t=min(1,max(0,(z-zChine)/max(1e-7,zTop-zChine)));
    x=(1-t)*xChine+t*xTop;
    y=(1-t)*yChine+t*yTop;
    rail=zTop;
  end WhalerEdge;

  model WhalerEnvelope "Restrict the section search to the part of the hull that can trap water"
    input Real distanceSquared,x,z,transom;
    output Real inside;
  equation
    inside=noEvent(if distanceSquared<=11 and z>=.15 and z<=1.45 and x>=transom+.015 then 1 else 0);
  end WhalerEnvelope;

  model WhalerMask "Clip a rolling lip with its carrier wave, including the rise above the rail"
    input Real x,y,z,xa,ya,za,xf,yf,zf;
    output Real excluded;
  protected
    Real t,beam,rail;
  equation
    t=(x-xa)/max(1e-7,xf-xa);
    beam=(1-t)*ya+t*yf;
    rail=(1-t)*za+t*zf;
    excluded=noEvent(if abs(y)<beam-.018 and z<=rail+.38 then 1 else 0);
  end WhalerMask;

  model TransmissionBlur "Soften the housing silhouette and distant depth samples at their own footprint"
    input Real eyeDistance,path,footprint,chop,housing;
    output Real amount;
  protected
    Ramp distant(value=eyeDistance,lower=14,upper=38);
    Ramp deep(value=path,lower=.6,upper=3);
    Ramp slope(value=footprint,lower=.75,upper=2);
    Ramp nearPath(value=path,lower=.03,upper=.48);
    Ramp pixels(value=footprint,lower=.7,upper=1.2);
  equation
    amount=max(min(1,distant.fraction*deep.fraction+.35*slope.fraction),
      max(chop*nearPath.fraction,.8*housing*(1-pixels.fraction)));
  end TransmissionBlur;

  model TransmissionSpread "Select a broader reconstruction only for resolvable blur"
    input Real eyeDistance,hit,surface,rayScale,duDx,dvDx,duDy,dvDy,width,height,chop,housing;
    output Real strength;
  protected
    TransmissionBlur blur(eyeDistance=eyeDistance,path=max(0,(hit-surface)*rayScale),
      footprint=sqrt(max((duDx*width)^2+(dvDx*height)^2,(duDy*width)^2+(dvDy*height)^2)),
      chop=chop,housing=housing);
  equation
    strength=noEvent(if blur.amount>.025 then blur.amount else 0);
  end TransmissionSpread;

  model NearBody "Limit the water path where a neighbouring depth texel missed the pressure housing"
    input Real portE,portN,portU,radius,axisE,axisN,axisU;
    input Real east,north,up,eyeE,eyeN,eyeU,path;
    output Real coverage,limited;
  protected
    Real scale,offset,e,n,z,along,radiusSquared;
    Ramp side(value=radiusSquared,lower=.6*scale*scale,upper=scale*scale);
    Ramp front(value=along,lower=-.95*scale,upper=-.70*scale);
  equation
    scale=max(1e-6,radius/portRadius);
    offset=.51*scale;
    e=portE-offset*axisE-east;
    n=portN-offset*axisN-north;
    z=portU-offset*axisU-up;
    along=-(e*eyeE+n*eyeN+z*eyeU);
    radiusSquared=max(0,e*e+n*n+z*z-along*along);
    coverage=noEvent(if radius>0 then (1-side.fraction)*front.fraction else 0);
    limited=path+coverage*(min(path,max(.04*scale,along+.25*scale))-path);
  end NearBody;

  model AerationTap "Texture taps follow the moving lip in material coordinates"
    input Real flowX,flowY,grainX,grainY,windSea,crest,u,age;
    output Real bubbleU,bubbleV,laceU,laceV,patternU,patternV;
  equation
    bubbleU=flowX+.105*grainX;
    bubbleV=flowY+.105*grainY;
    laceU=3*bubbleU+.13*grainY;
    laceV=3*bubbleV+.13*grainX;
    patternU=noEvent(if windSea>0 then .39*flowX+.18*grainX else 1.93*flowX+.19*grainY);
    patternV=noEvent(if windSea>0 then .76*flowY+.18*grainY else 2.6*crest-u+age+.19*grainX);
  end AerationTap;

  model Aeration "Bubble coverage along a rolling lip"
    input Real u,age,strength,grainX,grainY,bubbles,lace,pattern,windSea;
    output Real amount;
  protected
    Ramp spill(value=age,lower=.46,upper=.60);
    Ramp base(value=u,lower=.24,upper=.46);
    Ramp top(value=u,lower=.53,upper=.69);
    Ramp startWash(value=u,lower=.12,upper=.39);
    Ramp endWash(value=u,lower=.64,upper=.86);
    Ramp onset(value=age,lower=.26,upper=.47);
    Ramp foam(value=cells+fill,lower=.23,upper=.66);
    Real wash,jet,volume,fill,grain,cells;
  equation
    wash=startWash.fraction*(1-endWash.fraction);
    jet=base.fraction*(1-top.fraction);
    volume=jet*(.14+.23*onset.fraction+.32*grainX)+wash*.26*spill.fraction;
    grain=.52*bubbles+.37*lace+.23*grainY;
    cells=noEvent(if windSea>0 then grain+.19*(pattern-.38) else .69*grain+.34*pattern);
    fill=noEvent(if windSea>0 then volume*(.54+.92*pattern)+wash*.065 else volume*(.58+.38*pattern));
    amount=foam.fraction*strength*wash;
  end Aeration;

  model UnderSurface "Underwater light inside and outside Snell's window"
    input Real incidence,day,throughR,throughG,throughB,gate,foam,distance_m;
    output Real red,green,blue;
  protected
    Real back,air,light,column;
  equation
    light=.24+.76*day;
    back=light*(1-gate)*(1-.78*foam);
    air=gate*(1-.78*foam);
    column=.22+.78*day;
    red=.013*column+exp(-.18*distance_m)*(back*(.006+.016*incidence)+air*throughR+.48*light*.78*foam-.013*column);
    green=.105*column+exp(-.057*distance_m)*(back*(.053+.147*incidence)+air*throughG+.66*light*.78*foam-.105*column);
    blue=.145*column+exp(-.032*distance_m)*(back*(.083+.167*incidence)+air*throughB+.67*light*.78*foam-.145*column);
  end UnderSurface;

  model Facets "Resolve slope variance, masking and the reflected sky footprint"
    input Real scale,breakingWind,ripple,seaSlope,slopeFootprint,pixel,atlasWeight,puff,lull,windChop,refZ,incidence;
    output Real chop,footprintSlope,roughness,subpixel,slopeVariance,refractionVariance,spread,skyVisibility;
  protected
    Ramp rough(value=scale*(.3*breakingWind+.7*ripple),lower=1.8,upper=9);
    Ramp steep(value=seaSlope,lower=.10,upper=.34);
    Ramp breeze(value=ripple,lower=2,upper=12);
    Ramp coarse(value=pixel,lower=.11,upper=.85);
    Ramp horizon(value=refZ,lower=-spread-.035,upper=spread+.09);
    Ramp masking(value=incidence,lower=-.21,upper=roughness*1.34);
  equation
    chop=max(rough.fraction,steep.fraction);
    footprintSlope=min(.29,.45*slopeFootprint);
    roughness=sqrt((.054+.09*breeze.fraction+.08*chop)^2+footprintSlope^2);
    subpixel=max(coarse.fraction,1-atlasWeight);
    slopeVariance=.00512*max(0,ripple)*(1+.65*puff)*(1-.79*lull);
    refractionVariance=max(0,slopeVariance-.015)*(.4+.6*windChop)+.42*chop;
    spread=sqrt(slopeVariance)*(.83+.43*subpixel);
    skyVisibility=horizon.fraction*(.24+.76*masking.fraction);
  end Facets;

  model Column "Daylight, backlit troughs and shadow on a wind-driven crest"
    input Real height,sunCosine,day,storm,faceLight,throughCosine,chop,detail;
    output Real red,green,blue;
  protected
    Ramp highlight(value=height,lower=-.45,upper=.9);
    Ramp tip(value=height-.7*faceLight,lower=-.16,upper=.48);
    Real back,base,top;
  equation
    back=max(0,sunCosine)^3*highlight.fraction;
    base=1-detail*.37*chop*(1-tip.fraction);
    top=detail*day*(1-storm)*tip.fraction*(.31+.85*max(0,throughCosine)^3);
    red=base*((.001+day*(.002+.018*back))*(1-.8*storm)+.009*.8*storm)+.003*top;
    green=base*((.008+day*(.029+.163*back))*(1-.8*storm)+.026*.8*storm)+.126*top;
    blue=base*((.019+day*(.038+.124*back))*(1-.8*storm)+.036*.8*storm)+.092*top;
  end Column;

  model Shallows "Estimate clarity and breaking at the surveyed seabed"
    input Real depth,eyeZ,variance,height,scum;
    output Real opacity,weight,scatter,foam;
  protected
    Ramp wash(value=depth,lower=.045,upper=.28);
    Ramp sand(value=depth,lower=2,upper=6);
    Ramp deep(value=depth,lower=5,upper=12);
    Ramp angle(value=eyeZ,lower=.12,upper=.65);
    Ramp tip(value=height,lower=.05,upper=.29);
    Ramp lip(value=height-.39*depth,lower=.05,upper=.22);
    Ramp grain(value=scum,lower=.29,upper=.68);
    Ramp wet(value=depth,lower=.025,upper=.14);
  equation
    opacity=wash.fraction;
    weight=1-sand.fraction;
    scatter=variance*(1-.82*(1-deep.fraction)*angle.fraction);
    foam=tip.fraction*lip.fraction*grain.fraction*wet.fraction;
  end Shallows;

  model SeaBed "Upwelling sand radiance through the air-water interface"
    input Real r,g,b,day,storm,depth,viewPath,sunPath,bubbleDepth,scatter;
    output Real red,green,blue;
  protected
    Ramp deep(value=depth,lower=.5,upper=11);
    Ramp hazy(value=depth,lower=3.5,upper=10);
    Real glow,mixIn,path;
  equation
    glow=day*(1-.78*storm)*(1-deep.fraction);
    mixIn=day*(1-.72*storm)*(1-hazy.fraction)*exp(-bubbleDepth-scatter);
    path=sunPath+viewPath;
    red=r+.003*glow+mixIn*exp(-.22*path)*(.35-r-.003*glow);
    green=g+.066*glow+mixIn*exp(-.085*path)*(.46-g-.066*glow);
    blue=b+.054*glow+mixIn*exp(-.055*path)*(.35-b-.054*glow);
  end SeaBed;

  model ViewFog "Attenuation and downwelling radiance near the surface"
    input Real r,g,b,fogR,fogG,fogB,depth,thickness,zenith,day,storm;
    output Real red,green,blue;
  protected
    Ramp window(value=zenith,lower=.50,upper=.82);
    Real visibility,light;
  equation
    visibility=window.fraction+(1-window.fraction)*exp(-thickness*thickness);
    light=day*(1-.40*storm)*exp(-.064*depth)*zenith*zenith;
    red=fogR+visibility*(r*exp(-.12*depth)-fogR)+.018*light;
    green=fogG+visibility*(g*exp(-.096*depth)-fogG)+.110*light;
    blue=fogB+visibility*(b*exp(-.075*depth)-fogB)+.145*light;
  end ViewFog;
  annotation(Documentation(info="<html>
<p><code>MeshWeight</code> fades local displacement at the patch edge while
<code>BreakerTilt</code> limits steep shading slopes. Inspect the weight first if two adjacent
patches disagree in height.</p>
</html>"));
end OceanFinish;
