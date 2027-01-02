within Rumoca.Rendering;
package CruiserFinish "Reflections, flooded compartments and exposed laminate on a cabin cruiser"
  model CruiserSky "Equirectangular sky coordinates of a reflected view ray"
    input Real east,north,up,glass,gelcoat;
    output Real u,v,mip;
  equation
    u=.5+atan2(north,east)/6.2831853;
    v=(asin(min(1,max(0,up)))+.09)/1.66079633;
    mip=noEvent(if glass>0 then 1.5 elseif gelcoat>0 then 4 else 3);
  end CruiserSky;

  model DeckReflection "Reflected light on the painted deck and stainless fittings"
    input Real up,facing,metal,skyR,skyG,skyB;
    output Real red,green,blue;
  protected
    SurfaceDetail.Ramp horizon(value=up,lower=-.14,upper=.11);
    Real r,g,b,grey,coat,steel;
  equation
    r=skyR*(.08+.92*horizon.fraction);
    g=skyG*(.24+.76*horizon.fraction);
    b=skyB*(.34+.66*horizon.fraction);
    grey=.2126*r+.7152*g+.0722*b;
    coat=.028+.28*(1-min(1,max(0,facing)))^5;
    steel=.68*metal;
    red=r*coat+(.38*r+.62*grey)*steel;
    green=g*coat+(.38*g+.62*grey)*steel;
    blue=b*coat+(.38*b+.62*grey)*steel;
  end DeckReflection;

  model CruiserPanel "Stable variation of torn edges between panels"
    input Real panel;
    output Real seed;
  equation
    seed=5.23+panel*13.61;
  end CruiserPanel;

  model CruiserGlass "Angle-dependent reflection and transmission through tinted acrylic"
    input Real up,facing,hull,front,r,g,b,a,skyR,skyG,skyB;
    output Real red,green,blue,opacity;
  protected
    Real edge,reflection;
    SurfaceDetail.Ramp horizon(value=up,lower=-.06,upper=.09);
  equation
    edge=(1-min(1,abs(facing)))^4;
    reflection=if noEvent(hull>.5) then .09+.73*edge else .36+.60*edge;
    red=r*(1-reflection)+reflection*skyR*(.10+.90*horizon.fraction);
    green=g*(1-reflection)+reflection*skyG*(.28+.72*horizon.fraction);
    blue=b*(1-reflection)+reflection*skyB*(.32+.68*horizon.fraction);
    opacity=a*(if noEvent(hull>.5 and front<.5) then .30 else 1)+.47*edge;
  end CruiserGlass;

  model CruiserCabin "Warm reflected light under the valances and along the toe boards"
    input Real x,y,z,facing,metal,r,g,b;
    output Real red,green,blue;
  protected
    SurfaceDetail.Ramp trim(value=abs(y)+max(0,x-2.96),lower=.22,upper=.53);
    SurfaceDetail.Ramp well(value=abs(y),lower=.34,upper=.68);
    SurfaceDetail.Ramp toe(value=z,lower=.225,upper=.39);
    SurfaceDetail.Ramp wall(value=min(3.55-x,.822-abs(y)),lower=0,upper=.4);
    Real strip,lightWell,bounce,sheen;
  equation
    strip=exp(-abs(z-.34)*16)*trim.fraction;
    lightWell=exp(-12*abs(z-.685))*well.fraction;
    bounce=(1-metal)*(.295+.14*toe.fraction+.25*lightWell+.24*wall.fraction);
    sheen=metal*(.09+.43*abs(sin(8*min(1,max(0,facing))))^3);
    red=r*bounce+sheen+.028*strip;
    green=.89*(g*bounce+sheen)+.022*strip;
    blue=.78*(b*bounce+sheen)+.016*strip;
  end CruiserCabin;

  model CruiserGelcoat "Sea and sky reflected by intact gelcoat"
    input Real up,facing,rough,skyR,skyG,skyB;
    output Real red,green,blue;
  protected
    SurfaceDetail.Ramp horizon(value=up,lower=-.33,upper=.18);
    Real gain;
  equation
    gain=(.055+.50*(1-min(1,max(0,facing)))^5)*(1-rough);
    red=gain*skyR*(.085+.915*horizon.fraction);
    green=gain*skyG*(.21+.79*horizon.fraction);
    blue=gain*skyB*(.28+.72*horizon.fraction);
  end CruiserGelcoat;

  model CruiserWear "Weathered hull panel and extent of the fracture field"
    input Real health,r,g,b,x,z,centerX,centerZ,radius;
    output Real red,green,blue,damaged;
  protected
    Real wear;
  equation
    wear=.42*min(1,max(0,1-health/100));
    red=r*(1-.25*wear);
    green=g*(1-.31*wear);
    blue=b*(1-.43*wear);
    damaged=if noEvent(radius>.002 and (x-centerX)*(x-centerX)+(z-centerZ)*(z-centerZ)<(1.4*radius+.14)^2)
      then 1 else 0;
  end CruiserWear;

  model CrackNoise "Repeatable tear detail at the scale of one sector"
    input Real slot;
    output Real fraction;
  protected
    Real noise;
  equation
    noise=sin(slot*43.853)*2517.31;
    fraction=noise-noEvent(floor(noise));
  end CrackNoise;

  model CruiserFracture "Interpolate adjacent teeth and finer splinters at a torn opening"
    input Real x,z,centerX,centerZ,radius,seed;
    output Real lip,angle,width,tooth,cutout;
  protected
    Real sector,i,part,sub,j,torn,edge,splinter;
    CrackNoise a(slot=i-24*noEvent(floor(i/24))+seed);
    CrackNoise b(slot=i+1-24*noEvent(floor((i+1)/24))+seed);
    CrackNoise c(slot=j-72*noEvent(floor(j/72))+seed);
  equation
    angle=atan2(z-centerZ,x-centerX);
    sector=24*(angle/6.283185307+.5);
    i=noEvent(floor(sector));
    part=sector-i;
    tooth=a.fraction;
    torn=(1-part)*tooth+part*b.fraction-.5;
    sub=sector*3+seed;
    j=noEvent(floor(sub));
    splinter=(1-abs(2*(sub-j)-1))*c.fraction;
    edge=radius*(1+.112*sin(3*angle+seed)+.076*cos(7*angle-seed)+.28*torn+.047*splinter);
    lip=sqrt((x-centerX)*(x-centerX)+(z-centerZ)*(z-centerZ))-edge;
    width=min(.074,max(.023,.57*radius))*(.65+.55*tooth);
    cutout=if noEvent(lip<0) then 1 else 0;
  end CruiserFracture;

  model CruiserLaminate "Short radial strands over dark wet resin around the exposed edge"
    input Real x,z,seed,lip,angle,width,tooth,r,g,b;
    output Real red,green,blue,rough;
  protected
    Real sector,fibers,resin,cracks,phase,damage,coat,exposed;
    CrackNoise strand(slot=noEvent(floor(sector*12+seed))+tooth*17);
    CrackNoise speckle(slot=3.31*noEvent(floor(x*420))+11.9*noEvent(floor(z*420))+seed);
    CrackNoise fleck(slot=noEvent(floor(cracks))+seed*2);
    SurfaceDetail.Ramp rim(value=lip,lower=.62*width,upper=width);
    SurfaceDetail.Ramp layer(value=lip,lower=.002,upper=.22*width);
    SurfaceDetail.Ramp weave(value=strand.fraction,lower=.39,upper=.75);
    SurfaceDetail.Ramp clear(value=lip,lower=.36*width,upper=.98*width);
    SurfaceDetail.Ramp wet(value=cos(angle+.77),lower=-.9,upper=.72);
    SurfaceDetail.Ramp line(value=abs(phase-noEvent(floor(phase))-.46),lower=.018,upper=.056);
    SurfaceDetail.Ramp reach(value=lip,lower=width,upper=width+.10*max(.00001,fleck.fraction));
  equation
    sector=24*(angle/6.283185307+.5);
    fibers=(.14+.60*weave.fraction+.26*speckle.fraction)*(1-clear.fraction);
    resin=(.52+.48*wet.fraction)*(1-layer.fraction);
    cracks=31*(angle/6.283185307+.5);
    phase=cracks+fleck.fraction*.41+lip*(.72-fleck.fraction);
    damage=if noEvent(fleck.fraction>=.59) then (1-line.fraction)*(1-reach.fraction) else 0;
    coat=rim.fraction*(1-.41*damage);
    exposed=(1-rim.fraction)*(1-.41*damage);
    red=r*coat+exposed*(.049*resin+layer.fraction*(.30+.58*fibers));
    green=g*coat+exposed*(.041*resin+layer.fraction*(.238+.582*fibers));
    blue=b*coat+exposed*(.031*resin+layer.fraction*(.163+.527*fibers));
    rough=max(1-rim.fraction,.56*damage);
  end CruiserLaminate;

  model CruiserRoughness "Exposed fibres scatter the clearcoat highlight"
    input Real initialRoughness,rough;
    output Real result;
  equation
    result=initialRoughness*(1-rough)+.96*rough;
  end CruiserRoughness;

  model CruiserRipple "Sub-grid flow in a flooded compartment"
    input Real x,y,depth,speed,clock_s;
    output Real dx,dy,dry;
  protected
    Real a,b,c,amplitude;
    SurfaceDetail.Ramp motion(value=speed,lower=0,upper=.19);
    SurfaceDetail.Ramp water(value=depth,lower=0,upper=.02);
  equation
    a=cos(24*x+18*y-17.1*clock_s);
    b=cos(-22*x+38*y-20.7*clock_s);
    c=cos(64*x-26*y+26*clock_s);
    amplitude=.065*motion.fraction*water.fraction;
    dx=amplitude*(.8*a-.4*b+.5*c);
    dy=amplitude*(.6*a+.7*b-.2*c);
    dry=if noEvent(depth<.0007) then 1 else 0;
  end CruiserRipple;

  model CruiserSheen "Grazing-angle colour in a flooded compartment"
    input Real facing,a;
    output Real red,green,blue,opacity;
  protected
    Real sheen,gain;
  equation
    sheen=(1-min(1,abs(facing)))^3;
    gain=.026+sheen*.72;
    red=.28*gain;
    green=.46*gain;
    blue=.49*gain;
    opacity=a*(1-sheen)+.85*sheen;
  end CruiserSheen;
  annotation(Documentation(info="<html>
<p><code>CruiserSky</code> takes a reflected direction in east, north and up axes. A ray
pointing east lands halfway across the sky texture. The selected level of detail differs for
glass and painted surfaces.</p>
</html>"));
end CruiserFinish;
