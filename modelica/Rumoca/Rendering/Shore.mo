within Rumoca.Rendering;
package Shore "Shallow-water presentation in a frame following the shoreline"

  model ShoreSky "Dusk radiance along an east, north, up sight line"
    input Real east,north,up;
    output Real red,green,blue;
  protected
    Real t,zenith,along,glow,sun,p4,p16,p128,p256,p4096;
  equation
    t=min(1,max(0,(up+.045)/.695));
    zenith=t*t*(3-2*t);
    along=min(1,max(0,.789*east-.531*north+.294*up));
    glow=along^6;
    // Share squared powers between the broad solar halo and narrow disc.
    p4=along^4;
    p16=p4^4;
    p128=p16^8;
    p256=p128*p128;
    p4096=p256^16;
    sun=.19*(along*along^2*p4*p16*p16^2)+4*(p4*p16*p128*p256*p4096);
    red=(.38+.57*glow)*(1-zenith)+.078*zenith+sun;
    green=(.36+.16*glow)*(1-zenith)+.16*zenith+.66*sun;
    blue=(.54-.24*glow)*(1-zenith)+.36*zenith+.36*sun;
  end ShoreSky;

  model ShoreGround "Wet sand, ripples and dry land under the low sun"
    input Real east,north,offshore,footprint,low,broad,medium,fine,drift;
    input Real baseR,baseG,baseB,sunCosine,up,range_m;
    output Real red,green,blue;
  protected
    Real t,s,a,b,wet,sand,grain,bars,light,haze;
  equation
    t=min(1,max(0,(offshore+.65*(low+.5)+7)/6));
    s=min(1,max(0,(offshore+39)/17));
    wet=.8*t*t*(3-2*t);
    sand=s*s*(3-2*s);
    a=min(1,max(0,(footprint-.011)/.044));
    b=min(1,max(0,(footprint-.08)/.37));
    bars=sin(5.7*east+1.4*north+5*(drift+.5));
    grain=1.035+.29*medium+.14*broad+.38*fine*(1-a*a*(3-2*a))
      +.11*sand*bars*(1-b*b*(3-2*b));
    light=max(0,sunCosine);
    haze=1-exp(-.00165*.00165*range_m*range_m);
    red=baseR*grain*(1-.32*wet)*(.33+.12*up+.72*light)*(1-haze)+.69*haze;
    green=baseG*grain*(1-.41*wet)*(.26+.15*up+.35*light)*(1-haze)+.38*haze;
    blue=baseB*grain*(1-.51*wet)*(.31+.19*up+.18*light)*(1-haze)+.39*haze;
  end ShoreGround;

  model ShoreWave "Displacement in metres above mean tide"
    input Real east,north,offshore,clock_s;
    output Real elevation;
  protected
    Real a,b,crest,chop;
  equation
    a=min(1,max(0,offshore/28));
    b=min(1,max(0,(offshore+1)/5));
    crest=sin(.32*offshore-.027*north+.91*clock_s+.34*sin(.058*north));
    chop=.043*sin(.98*east+.27*north+1.6*clock_s);
    elevation=((.10+.17*a*a*(3-2*a))*crest+chop)*b*b*(3-2*b);
  end ShoreWave;

  model ShorePacket "Shared breaker phase for the lip, shallow bore, whitewater and drops"
    input Real north,clock_s,span,swell,wind;
    output Real age,strength,ragged,front,frame,weight,scale,runup,back,cover;
  protected
    constant Real tau=6.283185307179586;
    Real phase,duration,elapsed,run,rise,fall,entry,exitWeight,backTime;
    CoastCycle.CrestPattern packet(x=span,y=north,clock_s=clock_s,
      phase=phase-tau*noEvent(floor(phase/tau+.5)));
    CoastCycle.Amplitude sea(swell=swell,wind=wind);
    CoastCycle.BoreDuration timing(span=span,amplitude=sea.amplitude,waveX=.32,waveY=-.027);
    CoastCycle.BoreTravel travel(phase=age,span=span,duration=duration);
    CoastCycle.BoreTravel swash(phase=min(elapsed,duration),span=span,duration=duration);
    CoastCycle.LipFrame lip(age=age);
  equation
    phase=.25*tau+.91*clock_s+.32*span-.027*north;
    ragged=packet.ragged;
    strength=packet.strength;
    age=packet.age;
    duration=timing.duration;
    front=travel.remaining;
    scale=min(.68,.105+.64*sea.amplitude)*(.48+.68*strength)*1.5;
    frame=lip.frame;
    entry=min(1,max(0,(frame-.02)/.18));
    exitWeight=min(1,max(0,(frame-.69)/.18));
    weight=entry*entry*(3-2*entry)*(1-exitWeight*exitWeight*(3-2*exitWeight));
    elapsed=age-tau*noEvent(floor(age/tau));
    run=min(1,max(0,(elapsed-duration)/1.54));
    backTime=min(1,max(0,(elapsed-duration-1.35)/(6.12-duration-1.35)));
    back=backTime*backTime*(3-2*backTime);
    runup=swash.remaining-(4.2+1.2*strength)*run*(2-run)+(span+4.2+1.2*strength)*back;
    rise=min(1,max(0,(elapsed-.45)/.45));
    fall=min(1,max(0,(elapsed-5.48)/.78));
    cover=rise*rise*(3-2*rise)*(1-fall*fall*(3-2*fall));
  end ShorePacket;

  model ShoreRay "View ray reflected by swell and near-field capillary ripples"
    input Real east,north,clock_s,depth,range_m,slopeE,slopeN,eyeE,eyeN,eyeU;
    output Real rayE,rayN,rayU,fresnel;
  protected
    Real a,b,capillary,x,y,z,incidence;
  equation
    a=min(1,max(0,(range_m-24)/106));
    b=min(1,max(0,(depth-.07)/.28));
    capillary=(1-a*a*(3-2*a))*b*b*(3-2*b);
    x=-slopeE+.066*capillary*sin(6.7*north+4.3*east+3*clock_s);
    y=-slopeN-.047*capillary*cos(9.3*north-5.1*east+2*clock_s);
    z=1/sqrt(1+x*x+y*y);
    incidence=z*(x*eyeE+y*eyeN+eyeU);
    rayE=2*x*z*incidence-eyeE;
    rayN=2*y*z*incidence-eyeN;
    rayU=2*z*incidence-eyeU;
    fresnel=.028+.76*(1-min(1,max(0,incidence)))^4.2;
  end ShoreRay;

  model ShoreWater "Reflected sky, shallow bottom and foam on the breaking front"
    input Real depth,range_m,fresnel,skyR,skyG,skyB,age,edge,bubbles;
    output Real red,green,blue,opacity;
  protected
    Real a,b,c,d,fringe,bed,through,w,s;
  equation
    a=min(1,max(0,(age+.5)/.8));
    b=min(1,max(0,(age-1.2)/1.2));
    c=min(1,max(0,(abs(edge+.31*bubbles)-.06)/1.16));
    d=min(1,max(0,(bubbles-.28)/.46));
    fringe=.91*a*a*(3-2*a)*(1-b*b*(3-2*b))*(1-c*c*(3-2*c))*d*d*(3-2*d);
    bed=exp(-.84*max(0,depth));
    through=exp(-.0015*range_m);
    w=(1-fringe)*(1-fresnel);
    s=(1-fringe)*fresnel;
    red=through*(w*(.025+.215*bed)+s*skyR+.76*fringe)+.51*(1-through);
    green=through*(w*(.18+.25*bed)+s*skyG+.86*fringe)+.44*(1-through);
    blue=through*(w*(.235+.095*bed)+s*skyB+.86*fringe)+.51*(1-through);
    opacity=min(1,max(0,(depth+.06)*10000));
  end ShoreWater;

  model ShoreFilm "Water sheet spreading up the beach above the visible bed"
    input Real offshore,runup,back,depth,wave,east,north,clock_s;
    output Real height,edge,flowE,flowN;
  protected
    Real t;
  equation
    edge=offshore-runup;
    t=min(1,max(0,(abs(edge)-.02)/.62));
    height=max(wave,-depth)+.032+.035*(1-t*t*(3-2*t))*(1-back);
    flowE=east+.74*runup;
    flowN=north-.06*clock_s;
  end ShoreFilm;

  model ShoreLip "Sampled curling section blending into the background waves"
    input Real u,frame,age,north,ragged,wave,launchWave,depth,lip,weight,strength;
    output Real height,flowE,flowN,burst;
  protected
    Real a,b,c,seam,base;
  equation
    a=min(1,max(0,(u-.06)/.22));
    b=min(1,max(0,(u-.77)/.20));
    c=min(1,max(0,(frame-.32)/.19));
    seam=a*a*(3-2*a)*(1-b*b*(3-2*b));
    base=wave*(1-seam)+launchWave*seam;
    height=max(-depth-.16,base+lip*weight*(.60+.40*strength)-.105*(1-seam));
    flowE=north+.22*ragged;
    flowN=4.6*u-.64*age;
    burst=c*c*(3-2*c);
  end ShoreLip;

  model ShoreBubbles "Three bands of centred water grain"
    input Real large,medium,fine;
    output Real amount;
  equation
    amount=.5+.5*large+.32*medium+.18*fine;
  end ShoreBubbles;

  model ShoreFoam "Film and breaker coverage in linear light"
    input Real film,edge,weight,burst,bubbles,range_m,sunCosine,skyR,skyG,skyB;
    output Real red,green,blue,opacity;
  protected
    Real x,a,b,c,d,e,f,g,h,i,j,k,lace,rim,white,light,through,froth;
    Real face,wash,lip;
  equation
    x=edge+.85*(bubbles-.51);
    a=min(1,max(0,(x+.20)/.34));
    b=min(1,max(0,(abs(x)-.12)/1.58));
    lace=1-b*b*(3-2*b);
    c=min(1,max(0,(bubbles+.30*lace-.28)/.38));
    froth=lace*c*c*(3-2*c);
    wash=a*a*(3-2*a)*weight*(.15+.77*froth)*(1-.46*burst);
    d=min(1,max(0,(edge-.26)/.20));
    e=min(1,max(0,(edge-.52)/.27));
    rim=d*d*(3-2*d)*(1-e*e*(3-2*e));
    f=min(1,max(0,(bubbles+.40*rim+.14*burst-.26)/.42));
    white=rim*f*f*(3-2*f);
    g=min(1,max(0,(edge-.08)/.21));
    h=min(1,max(0,(edge-.76)/.22));
    i=min(1,max(0,(weight-.10)/.26));
    j=min(1,max(0,(range_m-115)/73));
    lip=g*g*(3-2*g)*(1-h*h*(3-2*h))*i*i*(3-2*i)*(1-j*j*(3-2*j));
    through=exp(-.0015*range_m);
    light=(.63+.37*min(1,max(0,sunCosine)))*white*(1-film);
    face=(1-white)*(1-film);
    red=through*((.19+.59*froth)*film+(.0273+.22*skyR)*face+.66*light)+.51*(1-through);
    green=through*((.28+.61*froth)*film+(.2184+.22*skyG)*face+.84*light)+.44*(1-through);
    blue=through*((.27+.62*froth)*film+(.2106+.22*skyB)*face+.83*light)+.51*(1-through);
    k=film*wash+(1-film)*lip;
    opacity=k*min(1,max(0,10000*(k-.012)));
  end ShoreFoam;

  model ShoreSpray "Ballistic drops released by a breaking lip"
    input Real north,phase,seed,age,front;
    output Real along,offshore,lift,visibility;
  protected
    Real t,life,a,b,c,d;
  equation
    t=phase+.85*age;
    life=t-noEvent(floor(t));
    along=north+.45*seed;
    offshore=front-life*(1.2+1.4*seed);
    lift=.28+life*(1.95-2*life);
    a=min(1,max(0,(age-.17)/.23));
    b=min(1,max(0,(age-.78)/.42));
    c=min(1,max(0,life/.17));
    d=min(1,max(0,(life-.56)/.34));
    visibility=a*a*(3-2*a)*(1-b*b*(3-2*b))*c*c*(3-2*c)*(1-d*d*(3-2*d));
  end ShoreSpray;

  model ShoreDrop "Coverage over a sprite centred on one spray droplet"
    input Real radius,visibility,range_m;
    output Real red,green,blue,opacity;
  protected
    Real a,b;
  equation
    a=min(1,max(0,(radius-.12)/.38));
    b=min(1,max(0,(range_m-32)/48));
    red=.87;
    green=.92;
    blue=.92;
    opacity=.49*visibility*(1-a*a*(3-2*a))*(1-b*b*(3-2*b));
  end ShoreDrop;
  annotation(Documentation(info="<html>
<p>For a dusk sky sample, give <code>ShoreSky</code> a sight line in east, north and up
coordinates. <code>ShoreGround</code> evaluates the material below this sky as the waterline
moves between wet and dry sand.</p>
</html>"));
end Shore;
