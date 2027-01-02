within Rumoca.Rendering;
package CruiserWater "Cabin cruiser hull clipping and visibility of deck-mounted lamps"
  model CruiserLocal "De-rotate the port, bow and keel around the pose origin"
    input Real east,north,up,originE,originN,originU,yaw,roll,pitch;
    output Real forward,port,vertical;
  protected
    Real e,n,z,h,l,v;
  equation
    e=east-originE;
    n=north-originN;
    z=up-originU;
    h=e*cos(yaw)+n*sin(yaw);
    l=n*cos(yaw)-e*sin(yaw);
    v=sin(pitch)*h+cos(pitch)*z;
    forward=cos(pitch)*h-sin(pitch)*z;
    port=cos(roll)*l+sin(roll)*v;
    vertical=cos(roll)*v-sin(roll)*l;
  end CruiserLocal;

  model CruiserStation "Interpolate two adjacent hull sections"
    input Real station,x0,w0,t0,k0,x1,w1,t1,k1;
    output Real halfBeam,top,keel;
  protected
    Real t;
  equation
    t=min(1,max(0,(station-x0)/(x1-x0)));
    halfBeam=w0*(1-t)+w1*t;
    top=t0*(1-t)+t1*t;
    keel=k0*(1-t)+k1*t;
  end CruiserStation;

  model Loft "The twenty-one degree deadrise, raked stem and curved transom"
    input Real station,halfBeam,keel,bow;
    output Real chine,rake,rounding;
  equation
    chine=keel+.85*halfBeam*.3838640350354158;
    rake=1.18*max(0,(station-1.5)/(bow-1.5))^2;
    rounding=.14*max(0,(-3.39-station)/.35);
  end Loft;

  model CruiserVertex "Forward projection of a point on the collision loft"
    input Real station,halfBeam,top,keel,bow,side,fraction,t;
    output Real x,y,z;
  protected
    Loft face(station=station,halfBeam=halfBeam,keel=keel,bow=bow);
  equation
    x=station-face.rake*(1-t)+face.rounding*fraction*fraction;
    y=side*halfBeam*fraction;
    z=if noEvent(t<.23) then keel+(face.chine-keel)*t/.23
      else face.chine+(top-face.chine)*(t-.23)/.77;
  end CruiserVertex;

  model BottomFixture "Position a lamp or camera a specified distance below the bottom plating"
    input Real station,halfBeam,top,keel,bow,side,fraction,clearance;
    output Real x,y,z;
  protected
    CruiserVertex face(station=station,halfBeam=halfBeam,top=top,keel=keel,
      bow=bow,side=side,fraction=fraction,t=.23*fraction/.85);
  equation
    x=face.x;
    y=face.y;
    z=face.z-clearance;
  end BottomFixture;

  model CruiserSection "Inverse of the three plating bands, shared by the water mask and hull breaches"
    input Real station,z,halfBeam,top,keel,bow;
    output Real stem,width;
  protected
    Loft face(station=station,halfBeam=halfBeam,keel=keel,bow=bow);
    Real t,fraction;
  equation
    t=min(1,max(0,if noEvent(z<face.chine) then .23*(z-keel)/(face.chine-keel)
      else .23+.77*(z-face.chine)/(top-face.chine)));
    stem=station-face.rake*(1-t);
    fraction=if noEvent(t<.23) then .85*t/.23 else if noEvent(t<.65) then .85+.122*(t-.23)/.42
      else .972+.028*(t-.65)/.35;
    width=halfBeam*fraction;
  end CruiserSection;

  model CruiserStem "Bracket the loft station whose raked stem meets the water sample"
    input Real x,bow,stem;
    output Real lower,upper,probe,valid;
  equation
    lower=x;
    upper=bow;
    probe=.5*(lower+upper);
    valid=if noEvent(x<stem-.006) then 1 else 0;
  end CruiserStem;

  model CruiserBisect "Keep the half of the interval containing the sample"
    input Real x,lo,hi,middle,stem;
    output Real lower,upper,probe;
  equation
    lower=if noEvent(stem<x) then middle else lo;
    upper=if noEvent(stem<x) then hi else middle;
    probe=.5*(lower+upper);
  end CruiserBisect;

  model CruiserMask "Restrict the deck wash, stem search and water mask to the local hull envelope"
    input Real x,y,z,stern,bow;
    output Real platform,inside,search;
  equation
    platform=if noEvent(x< -2.8 and z>.205 and z<.925 and abs(y)<2.2) then 1 else 0;
    inside=if noEvent(x>=stern and x<=bow and abs(y)<=1.62 and z>=-.77 and z<=1.36) then 1 else 0;
    search=if noEvent(x>1.5) then 1 else 0;
  end CruiserMask;

  model CruiserInside "Inset the water mask at the curved transom, side, deck and keel"
    input Real x,y,z,stern,transomBeam,width,top,keel;
    output Real excluded;
  protected
    Real aft;
  equation
    aft=stern+.14*min(1,abs(y)/transomBeam)^2;
    excluded=if noEvent(x>=aft+.004 and z>keel and z<top+.025 and abs(y)<width-.018) then 1 else 0;
  end CruiserInside;

  model CruiserPlatform "Attenuate water and refraction at a swim platform just below the surface"
    input Real x,y,z,viewX,viewY,viewZ;
    output Real opacity,bend;
  protected
    Real path,e,n,margin,active;
    SurfaceDetail.Ramp boundary(value=abs(margin),lower=.06,upper=.31);
    SurfaceDetail.Ramp deep(value=path,lower=.42,upper=.72);
    SurfaceDetail.Ramp cover(value=margin,lower=-.012,upper=.045);
    SurfaceDetail.Ramp rise(value=path,lower=.01,upper=.72);
  equation
    path=(z-.205)/max(.02,viewZ);
    active=if noEvent(viewZ>.02 and path>=0 and path<=.72) then 1 else 0;
    e=abs(x-path*viewX+4.14)-.47;
    n=abs(y-path*viewY)-1.27;
    margin=.16-sqrt(max(0,e)^2+max(0,n)^2)-min(max(e,n),0);
    bend=1-active*(1-boundary.fraction)*(1-deep.fraction);
    opacity=1-active*.92*(1-rise.fraction)*cover.fraction;
  end CruiserPlatform;

  model DeckHit "Nearest intersection of a searchlight ray with one tapered deck panel"
    input Real x,y,z,dx,dy,dz,limit,base,slope,x0,x1,w0,w1;
    output Real distance_m;
  protected
    Real denominator,t,xHit,yHit,width;
  equation
    denominator=dz-slope*dx;
    t=(base+slope*x-z)/(if noEvent(abs(denominator)<.0001) then 1 else denominator);
    xHit=x+t*dx;
    yHit=y+t*dy;
    width=w0+(w1-w0)*(xHit-x0)/(x1-x0);
    distance_m=if noEvent(abs(denominator)>=.0001 and t>0 and t<limit and xHit>=x0 and xHit<=x1
      and abs(yHit)<width) then t else limit;
  end DeckHit;

  model CruiserDeck "Clip the finite beam just short of the lit surface"
    input Real x,y,z,endX,endY,endZ,base,slope,x0,x1,w0,w1;
    output Real blocked;
  protected
    DeckHit ray(x=x,y=y,z=z,dx=endX-x,dy=endY-y,dz=endZ-z,limit=.999,
      base=base,slope=slope,x0=x0,x1=x1,w0=w0,w1=w1);
  equation
    blocked=if noEvent(ray.distance_m<.999) then 1 else 0;
  end CruiserDeck;

  model CruiserBeam "Visible searchlight cone"
    input Real position;
    output Real red,green,blue,opacity;
  equation
    red=1;
    green=.91;
    blue=.72;
    opacity=.10*position*position;
  end CruiserBeam;

  model CruiserShadow "Decode packed blocker depth and soften the deck intersection"
    input Real r,g,b,a,x,y,z,hitX,hitY,hitZ;
    output Real red,green,blue;
  protected
    Real blocker,depthMap,range_m;
    SurfaceDetail.Ramp occluded(value=range_m,lower=blocker+.035,upper=blocker+.10);
  equation
    range_m=sqrt((x-hitX)^2+(y-hitY)^2+(z-hitZ)^2);
    blocker=48*(65280*r+255*g)/65535;
    depthMap=if noEvent(a>.0015 and a<.006) then 1 else 0;
    red=(1-depthMap)*r+depthMap*(1-occluded.fraction);
    green=(1-depthMap)*g+depthMap*(1-occluded.fraction);
    blue=(1-depthMap)*b+depthMap*(1-occluded.fraction);
  end CruiserShadow;

  model CruiserNearby "Limit the water mask to the plan radius of the hull and swim platform"
    input Real east,north,originE,originN;
    output Real active;
  equation
    active=noEvent(if (east-originE)^2+(north-originN)^2<=34 then 1 else 0);
  end CruiserNearby;

  model CruiserLit "Skip surface scattering outside both lamp envelopes"
    input Real east,north,originE,originN,beam,glow,under;
    output Real active;
  protected
    SubmergedLamp.LampRange reach(x=east,y=north,originX=originE,originY=originN,beam=beam,glow=glow,under=under);
  equation
    active=max(reach.light,reach.fixture);
  end CruiserLit;
  annotation(Documentation(info="<html>
<p>Convert the water sample to hull coordinates with <code>CruiserLocal</code> before
interpolating sections with <code>CruiserStation</code>. Subtracting the pose origin first
keeps the clipping surface attached as the hull translates.</p>
</html>"));
end CruiserWater;
