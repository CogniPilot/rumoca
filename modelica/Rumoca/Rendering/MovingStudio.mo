within Rumoca.Rendering;
package MovingStudio "Tread finishes, robot enamel and the carry laboratory mirror"
  model StudioDeck "Orient the grain with each flight of stairs"
    input Real east,north,up,top,alongE,alongN;
    output Real woodU,woodV,treadU,treadV,paintU,paintV,cover;
  protected
    Real across,along,below;
    SurfaceDetail.Ramp skirt(value=below,lower=.023,upper=.0245);
  equation
    across=-east*alongN+north*alongE;
    along=east*alongE+north*alongN;
    below=2*top-up;
    cover=1-skirt.fraction;
    woodU=across/1.15;
    woodV=along/1.15;
    treadU=across*.94;
    treadV=along*.94;
    paintU=(east+north)*(1-cover)+across*cover;
    paintV=below*(1-cover)+along*cover;
  end StudioDeck;

  model StudioPaint
    input Real kind,cover,woodR,woodG,woodB,rubberR,rubberG,rubberB,paintR,paintG,paintB,r,g,b;
    output Real red,green,blue,relief,gloss;
  protected
    Real wood,rail,skinR,skinG,skinB,fiber,tintR,tintG,tintB;
  equation
    wood=noEvent(if kind>=1.5 and kind<2.5 then 1 else 0);
    rail=noEvent(if kind>=3.5 then 1 else 0);
    skinR=noEvent(if kind>=2.5 and kind<3.5 then .52*paintR elseif wood>0 then woodR else rubberR*(1-.48*rail));
    skinG=noEvent(if kind>=2.5 and kind<3.5 then .60*paintG elseif wood>0 then woodG else rubberG*(1-.27*rail));
    skinB=noEvent(if kind>=2.5 and kind<3.5 then .65*paintB elseif wood>0 then woodB else rubberB*(1-.04*rail));
    tintR=noEvent(if kind<.5 then 1.36*paintR else paintR*(.97-.67*rail)*(1-cover)+skinR*cover);
    tintG=noEvent(if kind<.5 then 1.36*paintG else paintG*(1-.63*rail)*(1-cover)+skinG*cover);
    tintB=noEvent(if kind<.5 then 1.36*paintB else paintB*(1.02-.58*rail)*(1-cover)+skinB*cover);
    red=r*tintR;
    green=g*tintG;
    blue=b*tintB;
    fiber=.26*tintR+.65*tintG+.09*tintB;
    relief=(.00021+.00104*cover*(1-wood))*fiber;
    gloss=.49+(.35-.36*wood)*cover-.085*fiber;
  end StudioPaint;

  model StudioRelief "Bound the normal displacement at a grazing view"
    input Real dx,dy,ux,uy,uz,vx,vy,vz,nx,ny,nz;
    output Real x,y,z;
  protected
    Real xx,xy,xz,yx,yy,yz,determinant,a,b,c,weight,scale,s,t,u,n;
  equation
    xx=vy*nz-vz*ny;
    xy=vz*nx-vx*nz;
    xz=vx*ny-vy*nx;
    yx=ny*uz-nz*uy;
    yy=nz*ux-nx*uz;
    yz=nx*uy-ny*ux;
    determinant=ux*xx+uy*xy+uz*xz;
    weight=noEvent(if determinant>0 then 1 elseif determinant<0 then -1 else 0)/max(abs(determinant),1e-10);
    a=(dx*xx+dy*yx)*weight;
    b=(dx*xy+dy*yy)*weight;
    c=(dx*xz+dy*yz)*weight;
    scale=1/max(1,6*sqrt(a*a+b*b+c*c));
    s=nx-a*scale;
    t=ny-b*scale;
    u=nz-c*scale;
    n=max(.000001,sqrt(s*s+t*t+u*u));
    x=s/n;
    y=t/n;
    z=u/n;
  end StudioRelief;

  model StudioEnamel "Project the enamel along three axes in the robot's rest frame"
    input Real x,y,z;
    output Real u,v,w;
  equation
    u=x/.4;
    v=y/.4;
    w=z/.4;
  end StudioEnamel;

  model StudioTooth
    input Real nx,ny,nz,xr,xg,xb,yr,yg,yb,zr,zg,zb,baseR,baseG,baseB;
    output Real red,green,blue,tooth;
  protected
    Real a,b,c,n,r,g,blueSample,gain;
  equation
    a=abs(nx)^4;
    b=abs(ny)^4;
    c=abs(nz)^4;
    n=max(a+b+c,.001);
    r=(a*xr+b*yr+c*zr)/n;
    g=(a*xg+b*yg+c*zg)/n;
    blueSample=(a*xb+b*yb+c*zb)/n;
    tooth=.25*r+.65*g+.1*blueSample-.62;
    gain=1+.18*tooth;
    red=baseR*gain;
    green=baseG*gain;
    blue=baseB*gain;
  end StudioTooth;

  model StudioGloss
    input Real roughness,tooth;
    output Real value;
  equation
    value=min(.6,max(.2,roughness+.35*tooth));
  end StudioGloss;

  model StudioGrid "Fade the one metre grid before it falls below a pixel"
    input Real x,y,dx,dy,r,g,b;
    output Real red,green,blue;
  protected
    Real u,v,ink;
    SurfaceDetail.Ramp line(value=min(u,v),lower=0,upper=1);
    SurfaceDetail.Ramp fade(value=max(dx,dy),lower=.025,upper=.23);
  equation
    u=abs(x-noEvent(floor(x-.5))-1)/max(.0001,dx);
    v=abs(y-noEvent(floor(y-.5))-1)/max(.0001,dy);
    ink=.33*(1-line.fraction)*(1-fade.fraction);
    red=r*(1-ink)+ink;
    green=g*(1-ink)+ink;
    blue=b*(1-ink)+ink;
  end StudioGrid;

  model StudioReflection
    input Real x,y,w,range_m;
    output Real u,v,gloss;
  protected
    SurfaceDetail.Ramp fade(value=range_m,lower=15,upper=90);
  equation
    u=.5*(x/w+1);
    v=.5*(y/w+1);
    gloss=.22-.12*fade.fraction;
  end StudioReflection;

  model StudioMirror "Add the reflected scene to the lit carry grid"
    input Real r,g,b,mr,mg,mb,gloss;
    output Real red,green,blue;
  equation
    red=r*(1-gloss)+mr*gloss;
    green=g*(1-gloss)+mg*gloss;
    blue=b*(1-gloss)+mb*gloss;
  end StudioMirror;

  model CartonPosition "Parcel bounds and grip shared by single and fleet views"
    input Real width, depth, height, heading, landingHalfHeight, handhold;
    output Real halfEast, halfNorth, center, slot;
  equation
    halfEast = noEvent(if abs(sin(heading))>.5 then depth/2 else width/2);
    halfNorth = noEvent(if abs(sin(heading))>.5 then width/2 else depth/2);
    center = 2*landingHalfHeight+height/2;
    slot = 2*landingHalfHeight+height-handhold;
  end CartonPosition;

  model Tread "Collision half extents to mesh dimensions and distances along the flight"
    input Real east, north, up, halfEast, halfNorth, halfUp, alongE, alongN;
    input Real pattern, pad, colored;
    output Real width, height, depth, startAt, endAt, top, halfAcross, bevel;
    output Real finish, riseMm, runMm;
  protected
    Real center, extent, kind;
  equation
    width = 2*halfEast;
    height = 2*halfUp;
    depth = 2*halfNorth;
    center = east*alongE+north*alongN;
    extent = noEvent(if abs(alongE)>0 then halfEast else halfNorth);
    startAt = center-extent;
    endAt = center+extent;
    top = up+halfUp;
    halfAcross = noEvent(if abs(alongE)>0 then halfNorth else halfEast);
    bevel = .006;
    riseMm = height*1000;
    runMm = extent*2000;
    kind = noEvent(if pattern<.5 then 1 elseif pattern<1.5 then 2 elseif pattern<2.5 then 3
      elseif pattern<3.5 then 4 elseif pattern<4.5 then 2 elseif pattern<5.5 then 1
      elseif pattern<6.5 then 4 else 3);
    finish = noEvent(if colored<.5 then 0 elseif pad>0 and pattern>3.5 and pattern<5.5 then
      3-kind else kind);
  end Tread;

  model RobotPart "Level zero is the visible shell, level one the reflected shadow caster"
    input Real level, optional, accessories;
    output Real visible, layer, shadow, intensity;
  equation
    visible = noEvent(if (abs(level)<.5 or abs(level-1)<.5) and (optional<.5 or accessories>0) then 1 else 0);
    layer = noEvent(if abs(level)<.5 then 0 else 1);
    shadow = noEvent(if abs(level-1)<.5 then 1 else 0);
    intensity = .84;
  end RobotPart;
  annotation(Documentation(info="<html>
<p><code>StudioDeck</code> uses the horizontal direction of a stair flight to orient its
grain. Supply that direction in east and north components so adjacent flights can turn while
their surface detail stays aligned.</p>
</html>"));
end MovingStudio;
