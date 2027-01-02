within Rumoca.Rendering;
package IslandFinish "Harbor reef, shoreline vegetation, torch flame and wreck sediment"
  model ReefColony "Resolve the calices in local branch coordinates"
    input Real x,y,z;
    output Real u,v,w;
  equation
    u=84*x;
    v=84*y;
    w=84*z;
  end ReefColony;

  model ReefCup "Staggered cups with a raised lip, fading below pixel resolution"
    input Real u,v,du,dv;
    output Real contrast;
  protected
    Real row,column,i,x,y,r;
    SurfaceDetail.Ramp rim(value=abs(r-.26),lower=.03,upper=.12);
    SurfaceDetail.Ramp cup(value=r,lower=.08,upper=.22);
    SurfaceDetail.Ramp blur(value=max(du,dv),lower=.18,upper=.60);
  equation
    row=v+.14*sin(.77*u);
    i=noEvent(floor(row));
    column=u+.5*(i-2*noEvent(floor(.5*i)));
    x=column-noEvent(floor(column))-.5;
    y=row-i-.5;
    r=sqrt(x*x+y*y);
    contrast=(.19*(1-rim.fraction)-.32*(1-cup.fraction))*(1-blur.fraction);
  end ReefCup;

  model ReefCalix "Blend three filtered projections over the original coral color"
    input Real u,v,w,du,dv,dw,nx,ny,nz,r,g,b;
    output Real red,green,blue;
  protected
    ReefCup yz(u=v,v=w,du=dv,dv=dw),xz(u=u,v=w,du=du,dv=dw),xy(u=u,v=v,du=du,dv=dv);
    Real x,y,z,gain;
  equation
    x=abs(nx)^4;
    y=abs(ny)^4;
    z=abs(nz)^4;
    gain=1+(x*yz.contrast+y*xz.contrast+z*xy.contrast)/max(.001,x+y+z);
    red=r*gain;
    green=g*gain;
    blue=b*gain;
  end ReefCalix;

  model ReefLeaf "Diffuse light transmitted through the thin leaf"
    input Real nx,ny,nz,sunX,sunY,sunZ,red,green,blue,sunR,sunG,sunB,baseR,baseG,baseB;
    output Real r,g,b;
  protected
    Real gain,incidence;
  equation
    incidence=nx*sunX+ny*sunY+nz*sunZ;
    gain=.095*max(0,-incidence);
    r=baseR+gain*red*sunR;
    g=baseG+gain*green*sunG;
    b=baseB+gain*blue*sunB;
  end ReefLeaf;

  model ReefFlamePosition "Face the viewer and bend the tip with the wind"
    input Real eyeX,eyeY,rootX,rootY,rootZ,leanX,leanY,x,h;
    output Real east,north,up;
  protected
    Real dx,dy,d,inv;
  equation
    dx=eyeX-rootX;
    dy=eyeY-rootY;
    d=sqrt(dx*dx+dy*dy);
    inv=1/max(.001,d);
    east=rootX+(x*noEvent(if d>.001 then dy*inv else 1)+leanX*h*h);
    north=rootY+(x*noEvent(if d>.001 then -dx*inv else 0)+leanY*h*h);
    up=rootZ+.18*h;
  end ReefFlamePosition;

  model ReefFlameColor "Blue base and luminous core with two oscillating length scales"
    input Real u,v,seconds,phase;
    output Real red,green,blue,alpha;
  protected
    Real t,h,center,width,edge,opacity,heat;
    SurfaceDetail.Ramp rim(value=edge,lower=.74,upper=1.18);
    SurfaceDetail.Ramp startFade(value=h,lower=0,upper=.036);
    SurfaceDetail.Ramp tipFade(value=h,lower=.90,upper=1.01);
    SurfaceDetail.Ramp mantle(value=edge,lower=.22,upper=.86);
    SurfaceDetail.Ramp ignition(value=h,lower=.04,upper=.25);
    SurfaceDetail.Ramp cooling(value=h,lower=.63,upper=.99);
    SurfaceDetail.Ramp base(value=h,lower=0,upper=.07);
  equation
    t=seconds+phase;
    h=v/(.87+.088*sin(14*t)+.038*sin(33*t+.4));
    center=.5+.054*h*sin(11*t-3*h)+.062*h*h*sin(17*t-5*h);
    width=.032*max(0,1-h)+.21*max(0,sin(3.14159*min(1,max(0,h))))^.85*(1-.54*h);
    edge=abs(u-center)/max(.003,width);
    opacity=(1-rim.fraction)*startFade.fraction*(1-tipFade.fraction);
    heat=(1-mantle.fraction)*ignition.fraction*(1-cooling.fraction);
    red=.23*(1-base.fraction)+(1.35+2.15*heat)*base.fraction;
    green=.11*(1-base.fraction)+(.09+2.66*heat)*base.fraction;
    blue=.36*(1-base.fraction)+(.005+1.345*heat)*base.fraction;
    alpha=noEvent(if opacity<.008 then 0 else .95*opacity);
  end ReefFlameColor;

  model ReefSediment "Prefer upward-facing wreck surfaces close to the seabed"
    input Real x,y,tile,clearance,dxX,dxY,dxZ,dyX,dyY,dyZ,front;
    output Real u,v,dust;
  protected
    Real nx,ny,nz;
    SurfaceDetail.Ramp slope(value=nz/max(1e-10,sqrt(nx*nx+ny*ny+nz*nz)),lower=.55,upper=.88);
    SurfaceDetail.Ramp above(value=clearance,lower=.45,upper=1.35);
  equation
    nx=dxY*dyZ-dxZ*dyY;
    ny=dxZ*dyX-dxX*dyZ;
    nz=front*(dxX*dyY-dxY*dyX);
    u=x/tile;
    v=y/tile;
    dust=slope.fraction*(1-above.fraction);
  end ReefSediment;

  model ReefWreckTint "Tint sand from the underlying photographic light level"
    input Real r,g,b,sandR,sandG,sandB,dust;
    output Real red,green,blue;
  protected
    Real light,mass;
  equation
    light=.72+.5*sqrt(max(0,.2126*r+.7152*g+.0722*b));
    mass=.48*dust;
    red=r*(1-mass)+mass*sandR*light;
    green=g*(1-mass)+mass*sandG*light;
    blue=b*(1-mass)+mass*sandB*light;
  end ReefWreckTint;

  model ReefWreckGrain "Millimetre relief and microfacet roughness"
    input Real roughness,grain,grainRoughness,dust;
    output Real surface,height;
  equation
    surface=roughness*(1-.7*dust)+grainRoughness*.7*dust;
    height=.0035*grain;
  end ReefWreckGrain;

  model ReefWreckSlope "Apply the same measured bed-normal perturbation to terrain and wrecks"
    input Real nx,ny,nz,dxX,dxY,dxZ,dyX,dyY,dyZ,dust,dx,dy;
    output Real normalX,normalY,normalZ;
  protected
    RasterMaterial.ReliefNormal relief(nx=nx,ny=ny,nz=nz,dxX=dxX,dxY=dxY,dxZ=dxZ,
      dyX=dyX,dyY=dyY,dyZ=dyZ,ux=0,vx=0,uy=0,vy=0,layer=1,scaleX=1,scaleY=1,
      bump=dust,r=0,g=dx,b=dy);
  equation
    normalX=noEvent(if dust>0 then relief.normalX else nx);
    normalY=noEvent(if dust>0 then relief.normalY else ny);
    normalZ=noEvent(if dust>0 then relief.normalZ else nz);
  end ReefWreckSlope;
  annotation(Documentation(info="<html>
<p><code>ReefColony</code> uses coordinates local to each branch. Pass those coordinates to
the cup pattern so that the fine detail follows the branch as its orientation changes.</p>
</html>"));
end IslandFinish;
