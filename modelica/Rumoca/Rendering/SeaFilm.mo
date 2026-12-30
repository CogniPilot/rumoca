// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SeaFilm "Wind streaks, sun highlights and foam coverage at the free surface"
  import Rumoca.Rendering.SurfaceDetail.Ramp;

  model CrestSample "Move the froth with the lip along the crest and sample across its windward slope"
    input Real along,across,slope,footprint;
    output Real u,v,detail;
  protected
    Ramp blur(value=footprint,lower=.08,upper=.55);
  equation
    u=.19*across+.06*sin(.57*across+.22*along);
    v=.48+.70*min(.28,max(-.28,slope));
    detail=1-blur.fraction;
  end CrestSample;

  model ShoreWash "Attenuate the secondary shore layer as the swell grows"
    input Real foam,shoreFoam,swell;
    output Real coverage;
  protected
    Ramp wave(value=swell,lower=.05,upper=.32);
  equation
    coverage=max(foam,shoreFoam*(1-.45*wave.fraction));
  end ShoreWash;

  model PierWash "Resolve a thin wash over the deck and the partially submerged fenders"
    input Real span,aboveDeck,planarCapture,foam;
    output Real deck,seeFender,clear;
  protected
    Ramp height(value=aboveDeck,lower=0,upper=.32);
    Real froth;
  equation
    froth=min(1,max(0,foam));
    deck=noEvent(if span<=0 and aboveDeck>0 and planarCapture<1.5 then .28+.72*max(froth,height.fraction) else 1);
    seeFender=noEvent(if planarCapture<1.5 and span<1.2 then 1 else 0);
    clear=1-froth;
  end PierWash;

  model Specular "Sun and moon reflection with unresolved slopes"
    input Real subpixel,variance,chop,distant,footprintSlope,moonHeight,moonCosine;
    output Real glintWidth,moon;
  protected
    Ramp moonrise(value=moonHeight,lower=0,upper=.025);
  equation
    glintWidth=.00012+.00188*subpixel+variance*(.006+.038*chop+.42*subpixel+.48*distant)+.25*footprintSlope^2;
    moon=moonrise.fraction*exp(260*log(max(.001,moonCosine)));
  end Specular;

  model Lighting "Darken gusts while preserving highlights and the illuminated horizon"
    input Real r,g,b,puff,day,cosine,windChop,visibility,detail,glint,moon;
    output Real red,green,blue;
  protected
    Ramp grazing(value=abs(cosine-.12),lower=.035,upper=.26);
    Real sheen,shade;
  equation
    shade=puff*(.6+.4*day);
    sheen=detail*day*windChop*(1-grazing.fraction)*visibility;
    red=r*(1-.38*shade)+.048*sheen+1.65*glint+.62*moon;
    green=g*(1-.30*shade)+.062*sheen+1.53*glint+.70*moon;
    blue=b*(1-.25*shade)+.076*sheen+1.36*glint+moon;
  end Lighting;

  model WhiteWater "Optical coverage of the lip and older foam"
    input Real active,history,chop,core,grain,detail;
    output Real density,film,fresh,residue;
  equation
    density=1-exp(-6*active);
    film=1-exp(-(1.82+1.48*chop)*history);
    fresh=density*(.52+detail*(.60*core-.30));
    residue=film*(.06+.74*grain);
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
    output Real scale,foam;
  equation
    scale=noEvent(if available<=.5 or (slender>.5 and planing>.5) then 0
      else if slender>.5 then .52 else 1);
    foam=1-(1-fresh)*(1-.80*residue);
  end BowWash;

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

  model SternEddy "Small waves displace the bubbles left at each stern"
    input Real east,north,seconds;
    output Real dx,dy;
  equation
    dx=.16*sin(north*2.6+.8*seconds);
    dy=.16*sin(east*2.6-.6*seconds);
  end SternEddy;

  model Bow "Dispersed foam from a sampled bow sheet"
    input Real coverage,lace,bubbles,shear,scale;
    output Real film;
  protected
    Real aeration;
    Ramp clusters(value=.54*lace+.46*bubbles+.23*shear+.12*aeration,lower=.34,upper=.74);
  equation
    aeration=coverage*(.42+.58*coverage);
    film=scale*aeration*(.052+.53*clusters.fraction);
  end Bow;

  model Trail "Foam along an animal's track"
    input Real coverage,threads,flecks;
    output Real film;
  protected
    Ramp wake(value=min(1,coverage),lower=.05,upper=.79);
    Ramp froth(value=.73*threads+.27*flecks+.16*wake.fraction,lower=.20,upper=.68);
  equation
    film=wake.fraction*(.11+.89*froth.fraction);
  end Trail;

  model Stern "A dispersed hull release observed in world coordinates"
    input Real coverage,froth,bubbles;
    output Real film;
  equation
    film=.055*coverage+froth*(.32+.41*bubbles);
  end Stern;

  model Fold "Hollow and aerated coverage of a rolling crest"
    input Real u,age,turn,windSea;
    output Real shade,remaining;
  protected
    Ramp startCrest(value=u,lower=.50,upper=.62);
    Ramp endCrest(value=u,lower=.71,upper=.83);
    Ramp startLip(value=age,lower=.32,upper=.42);
    Ramp endLip(value=age,lower=.49,upper=.60);
    Ramp startFoam(value=u,lower=.06,upper=.24);
    Ramp endFoam(value=u,lower=.78,upper=.96);
  equation
    shade=1-.42*startCrest.fraction*(1-endCrest.fraction)*startLip.fraction*(1-endLip.fraction);
    remaining=1-noEvent(if windSea>0 then .45*turn else startFoam.fraction*(1-endFoam.fraction));
  end Fold;

  model FoamLight "Shadow, sunset and horizon haze over the final two layers"
    input Real r,g,b,day,storm,sunHeight,cosine,shade,foam,roughSea,stern,distance_m;
    output Real red,green,blue,haze;
  protected
    Ramp noon(value=sunHeight,lower=0,upper=.36);
    Ramp horizon(value=distance_m,lower=180,upper=540);
    Real exposure,light,alpha,base,coverage;
  equation
    exposure=day*(1-.51*storm);
    light=.75+.32*max(0,cosine);
    alpha=min(1,foam*(.86+.18*roughSea));
    base=(1-alpha)*(1-stern);
    coverage=light*(alpha*(1-stern)+stern*(.84+.16*max(0,cosine)));
    red=r*base+coverage*(1-.61*shade)*(.06+exposure*(.80+.02*noon.fraction));
    green=g*base+coverage*(1-.49*shade)*(.10+exposure*(.52+.31*noon.fraction));
    blue=b*base+coverage*(1-.34*shade)*(.14+exposure*(.32+.48*noon.fraction));
    haze=1-exp(-(.0021+.004*storm)*max(0,distance_m-22))*(1-horizon.fraction);
  end FoamLight;
end SeaFilm;
