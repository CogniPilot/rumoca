// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SeaFilm "Wind streaks, sun highlights and foam coverage at the free surface"
  import Rumoca.Rendering.SurfaceDetail.Ramp;

  model CrestSample "Move the froth with the lip along the crest and sample across its windward slope"
    input Real east,north,travelE,travelN,bearing,slopeE,slopeN,footprint;
    output Real u,v,detail,along,across,slope,grainU,grainV;
  protected
    OceanMesh.LocalAxes lip(east=east,north=north,originEast=travelE,originNorth=travelN,heading=bearing);
    OceanMesh.LocalAxes tilt(east=slopeE,north=slopeN,originEast=0,originNorth=0,heading=bearing);
    Ramp blur(value=footprint,lower=.08,upper=.55);
  equation
    along=lip.along;
    across=lip.across;
    slope=tilt.along;
    u=.19*across+.06*sin(.57*across+.22*along);
    v=.48+.70*min(.28,max(-.28,slope));
    detail=1-blur.fraction;
    grainU=.24*along;
    grainV=.15*across;
  end CrestSample;

  model CrestCurl "Distort the crest in the frame of the breaking wave"
    input Real along,across,grainX,grainY;
    output Real u,v;
  equation
    u=.82*along+.32*grainX;
    v=.56*across+.32*grainY;
  end CrestCurl;

  model CrestLace "Stretch fine foam along the lip and perturb it with resolved wave slopes"
    input Real along,across,curlX,curlY,grainX,grainY,slopeE,slopeN;
    output Real u,v;
  equation
    u=1.29*along+.26*curlX+.13*grainX+.065*slopeE;
    v=.41*across+.26*curlY+.13*grainY+.065*slopeN;
  end CrestLace;

  model ShoreWash "Attenuate the secondary shore layer as the swell grows"
    input Real foam,shoreFoam,swell;
    output Real coverage;
  protected
    Ramp wave(value=swell,lower=.05,upper=.32);
  equation
    coverage=max(foam,shoreFoam*(1-.45*wave.fraction));
  end ShoreWash;

  model PierWash "Resolve a thin wash over the deck and the partially submerged fenders"
    input Real span,surfaceZ,deckZ,planarCapture,foam;
    output Real deck,seeFender,clear;
  protected
    Real aboveDeck;
    Ramp height(value=aboveDeck,lower=0,upper=.32);
    Real froth;
  equation
    aboveDeck=surfaceZ-deckZ;
    froth=min(1,max(0,foam));
    deck=noEvent(if span<=0 and aboveDeck>0 and planarCapture<1.5 then .28+.72*max(froth,height.fraction) else 1);
    seeFender=noEvent(if planarCapture<1.5 and span<1.2 then 1 else 0);
    clear=1-froth;
  end PierWash;

  model PierOpacity "Fender transmission is confined to the unreflected clear layer"
    input Real opacity,deck,clear,transmission,fresnel;
    output Real alpha;
  equation
    alpha=opacity*deck*(1-transmission*(1-fresnel)*clear);
  end PierOpacity;

  model Specular "Sun and moon reflection with unresolved slopes"
    input Real subpixel,variance,chop,distant,footprintSlope,moonHeight,moonCosine;
    output Real glintWidth,moon,threshold;
  protected
    Ramp moonrise(value=moonHeight,lower=0,upper=.025);
  equation
    glintWidth=.00012+.00188*subpixel+variance*(.006+.038*chop+.42*subpixel+.48*distant)+.25*footprintSlope^2;
    moon=moonrise.fraction*exp(260*log(max(.001,moonCosine)));
    threshold=.00015;
  end Specular;

  model Lighting "Darken gusts while preserving highlights and the illuminated horizon"
    input Real r,g,b,puff,day,cosine,windChop,visibility,detail,directSun,solar,specular,moon;
    output Real red,green,blue;
  protected
    Ramp grazing(value=abs(cosine-.12),lower=.035,upper=.26);
    Real sheen,shade,glint;
  equation
    glint=directSun*solar*specular;
    shade=puff*(.6+.4*day);
    sheen=detail*day*windChop*(1-grazing.fraction)*visibility;
    red=r*(1-.38*shade)+.048*sheen+1.65*glint+.62*moon;
    green=g*(1-.30*shade)+.062*sheen+1.53*glint+.70*moon;
    blue=b*(1-.25*shade)+.076*sheen+1.36*glint+moon;
  end Lighting;

  model WhiteWater "Optical coverage of the lip and older foam"
    input Real active,history,chop,core,grain,detail;
    output Real density,film,fresh,residue,showRidge,showResidue;
  equation
    density=1-exp(-6*active);
    film=1-exp(-(1.82+1.48*chop)*history);
    fresh=density*(.52+detail*(.60*core-.30));
    residue=film*(.06+.74*grain);
    showRidge=noEvent(if density>.006 then 1 else 0);
    showResidue=noEvent(if film>.006 then 1 else 0);
  end WhiteWater;

  model Ridge "Resolve the fine breaking edge at crest speed"
    input Real slope,lace,grain,subpixel,core,density,detail;
    output Real coverage;
  protected
    Ramp lip(value=abs(slope+.028+.068*(lace-.5)+.055*(grain-.5)),lower=.007,upper=.114+.04*subpixel);
    Ramp ridge(value=lace+.16*core+.19*density+.18*grain,lower=.19,upper=.65);
  equation
    coverage=density*(.50*(1-detail)+detail*(.05+ridge.fraction)*(.10+.96*(1-lip.fraction)));
  end Ridge;

  model ResidueGrain "Drifting streaks and smaller bubbles crossing the main wind axis"
    input Real east,north,grainX,grainY,slopeE,slopeN,bearing,seconds;
    output Real threadU,threadV,bubbleU,bubbleV;
  protected
    OceanMesh.LocalAxes drift(east=east+.13*grainX+.40*slopeE,north=north+.13*grainY+.40*slopeN,
      originEast=0,originNorth=0,heading=bearing);
    Real x,y;
  equation
    x=.72*drift.along;
    y=1.6*drift.across;
    threadU=.28*x-.17*y;
    threadV=.17*x+.28*y;
    bubbleU=.46*x+.81*y+.035*seconds;
    bubbleV=.46*y-.81*x+.035*seconds;
  end ResidueGrain;

  model Residue "Downwind foam network"
    input Real threads,bubbles,film,grain;
    output Real coverage;
  protected
    Ramp network(value=.45*threads+.55*bubbles+.17*film+.12*grain,lower=.24,upper=.61);
  equation
    coverage=film*(.015+.98*network.fraction);
  end Residue;

  model BowWash "Select the resolved bow layer and combine fresh and dispersed whitecaps"
    input Real slender,planing,available,fresh,residue;
    output Real scale,foam,radius;
  equation
    scale=noEvent(if available<=.5 or (slender>.5 and planing>.5) then 0
      else if slender>.5 then .52 else 1);
    foam=1-(1-fresh)*(1-.80*residue);
    radius=4;
  end BowWash;

  model BowDrift "Follow bow foam as the current carries it away from the hull"
    input Real east,north,driftE,driftN,seconds;
    output Real x,y,u,v;
  equation
    x=east-driftE;
    y=north-driftN;
    u=.47*x+.025*seconds;
    v=.47*y-.018*seconds;
  end BowDrift;

  model BowShear "Displace the hull-local sheet and retain the signed shear for its grain"
    input Real along,across,sampleX,sampleY;
    output Real x,y,shearX,shearY;
  equation
    shearX=sampleX-.5;
    shearY=sampleY-.5;
    x=along+.085*shearX;
    y=across+.12*shearY;
  end BowShear;

  model BowGrain "Advect patches of entrained air independently of the hull"
    input Real x,y,seconds,shearX,shearY;
    output Real laceX,laceY,bubbleX,bubbleY;
  protected
    Real a,b;
  equation
    a=x+.12*shearX;
    b=y+.12*shearY;
    laceX=1.34*a;
    laceY=1.34*b;
    bubbleX=2.7*a+1.8*b+.06*seconds;
    bubbleY=2.7*b-1.8*a+.06*seconds;
  end BowGrain;

  model SternWindow "Reject points outside the advected stern field before adding the local eddy"
    input Real east,north,driftE,driftN,originE,originN,scaleE,scaleN;
    output Real x,y,u,v,inside;
  equation
    x=east-driftE;
    y=north-driftN;
    u=(x-originE)*scaleE;
    v=(y-originN)*scaleN;
    inside=noEvent(if scaleE>0 and min(u,v)>=0 and max(u,v)<=1 then 1 else 0);
  end SternWindow;

  model SternEddy "Small waves displace the stern coverage and entrained bubbles together"
    input Real east,north,u,v,scaleE,scaleN,seconds;
    output Real fieldU,fieldV,x,y;
  protected
    Real dx,dy;
  equation
    dx=.16*sin(north*2.6+.8*seconds);
    dy=.16*sin(east*2.6-.6*seconds);
    fieldU=u+dx*scaleE;
    fieldV=v+dy*scaleN;
    x=east+dx;
    y=north+dy;
  end SternEddy;

  model SternGrain "Sample bubbles only on a measurable release of foam"
    input Real x,y,coverage;
    output Real u,v,visible;
  equation
    u=1.46*x;
    v=1.46*y;
    visible=noEvent(if coverage>=.01 then 1 else 0);
  end SternGrain;

  model Bow "Dispersed foam from a sampled bow sheet"
    input Real coverage,lace,bubbles,shear,scale,previous;
    output Real film;
  protected
    Real aeration;
    Ramp clusters(value=.54*lace+.46*bubbles+.23*shear+.12*aeration,lower=.34,upper=.74);
  equation
    aeration=coverage*(.42+.58*coverage);
    film=max(previous,scale*aeration*(.052+.53*clusters.fraction));
  end Bow;

  model TrailGrain "Advect wakes downwind with two overlapping scales of aeration"
    input Real east,north,seconds,windE,windN;
    output Real threadU,threadV,fleckU,fleckV;
  protected
    Real x,y;
  equation
    x=east-.10*seconds*windE;
    y=north-.10*seconds*windN;
    threadU=.64*x;
    threadV=.64*y;
    fleckU=(.80*x+.60*y)*.37+.27;
    fleckV=(-.60*x+.80*y)*.37+.27;
  end TrailGrain;

  model Trail "Foam along an animal's track"
    input Real coverage,threads,flecks,previous;
    output Real film;
  protected
    Ramp wake(value=min(1,coverage),lower=.05,upper=.79);
    Ramp froth(value=.73*threads+.27*flecks+.16*wake.fraction,lower=.20,upper=.68);
  equation
    film=max(previous,wake.fraction*(.11+.89*froth.fraction));
  end Trail;

  model Stern "A dispersed hull release observed in world coordinates"
    input Real coverage,froth,bubbles;
    output Real film;
  equation
    film=.055*coverage+froth*(.32+.41*bubbles);
  end Stern;

  model Fold "Hollow and aerated coverage of a rolling crest"
    input Real u,age,turn,windSea,r,g,b,foam,aerated;
    output Real red,green,blue,coverage;
  protected
    Real shade,remaining;
    Ramp startCrest(value=u,lower=.50,upper=.62);
    Ramp endCrest(value=u,lower=.71,upper=.83);
    Ramp startLip(value=age,lower=.32,upper=.42);
    Ramp endLip(value=age,lower=.49,upper=.60);
    Ramp startFoam(value=u,lower=.06,upper=.24);
    Ramp endFoam(value=u,lower=.78,upper=.96);
  equation
    shade=1-.42*startCrest.fraction*(1-endCrest.fraction)*startLip.fraction*(1-endLip.fraction);
    remaining=1-noEvent(if windSea>0 then .45*turn else startFoam.fraction*(1-endFoam.fraction));
    red=r*shade;
    green=g*shade;
    blue=b*shade;
    coverage=max(foam*remaining,aerated);
  end Fold;

  model FoamLight "Shadow, sunset and horizon haze over the final two layers"
    input Real r,g,b,day,storm,sunHeight,cosine,shade,foam,roughSea,stern,distance_m;
    input Real skyR,skyG,skyB;
    output Real red,green,blue,haze;
  protected
    Ramp noon(value=sunHeight,lower=0,upper=.36);
    Ramp horizon(value=distance_m,lower=180,upper=540);
    Real exposure,light,alpha,base,coverage,bodyR,bodyG,bodyB;
  equation
    exposure=day*(1-.51*storm);
    light=.75+.32*max(0,cosine);
    alpha=min(1,foam*(.86+.18*roughSea));
    base=(1-alpha)*(1-stern);
    coverage=light*(alpha*(1-stern)+stern*(.84+.16*max(0,cosine)));
    bodyR=r*base+coverage*(1-.61*shade)*(.06+exposure*(.80+.02*noon.fraction));
    bodyG=g*base+coverage*(1-.49*shade)*(.10+exposure*(.52+.31*noon.fraction));
    bodyB=b*base+coverage*(1-.34*shade)*(.14+exposure*(.32+.48*noon.fraction));
    haze=1-exp(-(.0021+.004*storm)*max(0,distance_m-22))*(1-horizon.fraction);
    red=(1-haze)*bodyR+haze*skyR;
    green=(1-haze)*bodyG+haze*skyG;
    blue=(1-haze)*bodyB+haze*skyB;
  end FoamLight;
  annotation(Documentation(info="<html>
<p>Use <code>CrestSample</code> to carry froth along the moving lip and sample across it.
Evaluate <code>CrestCurl</code> in the same local frame so the foam follows the breaker as it
turns.</p>
</html>"));
end SeaFilm;
