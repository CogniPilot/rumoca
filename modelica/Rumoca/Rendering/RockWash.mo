// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package RockWash "Foam transport and impact spray where the waterline cuts an ellipsoid"
  constant Real halfRing=16;
  constant Real tau=2*atan2(0,-1);

  model Layout
    output Real sides,count,capacity;
  equation
    sides=halfRing;
    count=2*halfRing;
    capacity=768;
  end Layout;

  model Frame "Discard stale jets on seeks and retain a paused frame without transporting foam"
    input Real visible,detail,clock_s,previous,valid;
    output Real reset,advance,dt,clearDrops,drawDrops;
  protected
    Real elapsed;
  equation
    elapsed=clock_s-previous;
    reset=noEvent(if visible<=0 or valid<=0 or elapsed<0 or elapsed>.3 then 1 else 0);
    advance=noEvent(if visible>0 and (reset>0 or elapsed>0) then 1 else 0);
    dt=noEvent(if reset>0 then 0 else elapsed);
    clearDrops=noEvent(if detail<2 then 1 else reset);
    drawDrops=noEvent(if detail>=2 then advance else 0);
  end Frame;

  model Boulder "Resolve a transformed unit sphere into horizontal sections that shift with height"
    input Real xx,yx,zx,xy,yy,zy,xz,yz,zz,tx,ty,tz,cx,cy;
    output Real x,y,z,h,sx,sy,ax,ay,bx,by;
  protected
    Real nx,ny,nz,chooseX,px,py,pz,ux,uy,uz,m,vx,vy,vz;
  equation
    x=cx+tx;
    y=cy+ty;
    z=tz;
    h=max(1e-12,sqrt(zx*zx+zy*zy+zz*zz));
    nx=zx/h;
    ny=zy/h;
    nz=zz/h;
    chooseX=noEvent(if abs(nx)<.9 then 1 else 0);
    px=-(1-chooseX)*nz;
    py=chooseX*nz;
    pz=(1-chooseX)*nx-chooseX*ny;
    m=max(1e-12,sqrt(px*px+py*py+pz*pz));
    ux=px/m;
    uy=py/m;
    uz=pz/m;
    vx=ny*uz-nz*uy;
    vy=nz*ux-nx*uz;
    vz=nx*uy-ny*ux;
    sx=xx*nx+xy*ny+xz*nz;
    sy=yx*nx+yy*ny+yz*nz;
    ax=xx*ux+xy*uy+xz*uz;
    ay=yx*ux+yy*uy+yz*uz;
    bx=xx*vx+xy*vy+xz*vz;
    by=yx*vx+yy*vy+yz*vz;
  end Boulder;

  model Offset "Horizontal offset at a given angle on the sloping waterline"
    input Real ax,ay,bx,by,angle,scale;
    output Real dx,dy;
  protected
    Real u,v;
  equation
    u=scale*cos(angle);
    v=scale*sin(angle);
    dx=ax*u+bx*v;
    dy=ay*u+by*v;
  end Offset;

  model Face "Probe the incident wave on the seaward side"
    input Real x,y,ax,ay,bx,by,waveX,waveY;
    output Real angle,dx,dy,east,north;
  protected
    Offset point(ax=ax,ay=ay,bx=bx,by=by,angle=angle,scale=1);
  equation
    angle=atan2(-waveX*bx-waveY*by,-waveX*ax-waveY*ay);
    dx=point.dx;
    dy=point.dy;
    east=x+dx;
    north=y+dy;
  end Face;

  model Waterline "Track the filtered rise even when the wave overtops the stone"
    input Real level,oldLevel,oldRise,dt,x,y,z,h,sx,sy,dx,dy,cx,cy;
    output Real rise,active,centerX,centerY,scale,px,py,u,v,radius,immersion;
  protected
    Real fraction;
  equation
    rise=noEvent(if dt>0 then oldRise+(1-exp(-dt*12))*((level-oldLevel)/max(1e-12,dt)-oldRise) else 0);
    fraction=(level-z)/h;
    active=noEvent(if abs(fraction)<1 then 1 else 0);
    centerX=x+sx*fraction;
    centerY=y+sy*fraction;
    scale=sqrt(max(0,1-fraction*fraction));
    px=centerX+scale*dx;
    py=centerY+scale*dy;
    u=px-cx;
    v=py-cy;
    radius=sqrt(dx*dx+dy*dy)*scale;
    immersion=(1-abs(fraction))*h;
  end Waterline;

  model Impact "Only a rising crest launches a jet. Bubbles also travel down both flanks in calmer seas."
    input Real level,tide,bed,immersion,rise,radius,px,py,originX,originY,phase,waveX,waveY;
    input Real dt,detail,eyeX,eyeY,eyeZ,carry,oldFoam;
    output Real wet,front,travel,decay,count,remainder,speed;
  protected
    Real angle,swash,head,energy,source,range_m,rate,total,emission;
  equation
    wet=min(1,max(0,(level-bed)/.11))*min(1,max(0,immersion/.11));
    angle=phase+(px-originX)*waveX+(py-originY)*waveY;
    swash=min(1,max(0,(sin(angle)-.35)/.65));
    head=level-tide+.18*rise;
    energy=min(1,max(0,(head-.085)*3.7))*min(1,max(0,(rise-.12)*3.5))*wet;
    source=min(1,max(0,wet*.82*swash+energy));
    front=max(source,oldFoam*exp(-dt*2.25));
    travel=(1.65+energy*2)*dt*(2*halfRing)/(tau*max(.18,radius));
    decay=exp(-dt*.89);
    range_m=sqrt((px-eyeX)^2+(py-eyeY)^2+(level-eyeZ)^2);
    rate=min(1,max(0,1.4-range_m/24));
    emission=noEvent(if detail>=3 then 1660 elseif detail>=2 then 640 else 0);
    total=carry+dt*energy*rate*min(1,radius*1.7)*emission;
    count=noEvent(floor(total));
    remainder=total-count;
    speed=sqrt(2*9.81*(energy*.68));
  end Impact;

  model Trace "Mirror the upstream samples about the impact face"
    input Real i,travel;
    output Real a,b,mix;
  protected
    Real position;
  equation
    position=max(0,i-travel);
    a=noEvent(floor(position));
    b=noEvent(if a>0 then 2*halfRing-a else 0);
    mix=position-a;
  end Trace;

  model Advect
    input Real a,b,c,d,mix,decay;
    output Real port,starboard;
  equation
    port=decay*(a+mix*(b-a));
    starboard=decay*(c+mix*(d-c));
  end Advect;

  model Strip "Extend more foam away from the impact side of the ellipse"
    input Real x,y,ax,ay,bx,by,angle,scale,i,wet,bubbles;
    output Real nearX,nearY,farX,farY,foam;
  protected
    Offset point(ax=ax,ay=ay,bx=bx,by=by,angle=angle+tau*i/(2*halfRing),scale=scale);
    Real spread;
  equation
    foam=wet*bubbles;
    spread=1+(.1+.49*foam)/max(.09,sqrt(point.dx^2+point.dy^2));
    nearX=x+.83*point.dx;
    nearY=y+.83*point.dy;
    farX=x+spread*point.dx;
    farY=y+spread*point.dy;
  end Strip;

  model Drop "A parcel leaves the rising waterline with wind drift proportional to its radius"
    input Real x,y,ax,ay,bx,by,angle,scale,speed,windX,windY,surface,clock_s,dt,i,count;
    input Real direction,reach,sizeSample,age,lift;
    output Real east,north,up,birth,ve,vn,vu,radius,level,clearance;
  protected
    Offset point(ax=ax,ay=ay,bx=bx,by=by,angle=angle+(direction-.5)*1.76,scale=1);
    Real outward,drift;
  equation
    outward=speed*(.13+.52*reach)/max(.1,sqrt(point.dx^2+point.dy^2));
    radius=.005+.021*sizeSample^2;
    drift=radius*5;
    east=x+scale*point.dx;
    north=y+scale*point.dy;
    up=surface+.024;
    birth=clock_s-dt*(i+age)/count;
    ve=point.dx*outward+windX*drift;
    vn=point.dy*outward+windY*drift;
    vu=speed*(.42+.95*lift);
    level=surface;
    clearance=.032;
  end Drop;
  annotation(Documentation(info="<html>
<p><code>Layout</code> supplies 32 samples around a rock and capacity for 768 spray entries.
When seeking through a recording, discard stale jets before showing the new waterline.</p>
</html>"));
end RockWash;
