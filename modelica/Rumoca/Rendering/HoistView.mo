// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package HoistView "Carrier and suspended vehicle frames for the port davit"
  import Lift=Rumoca.Marine.Harbor.PortLift;

  model Layout "All elevations are measured from the carrier datum"
    output Real liftX,hingeY,subKeel,davitReach,tipZ,bridleHeight;
  equation
    liftX=Lift.mountX;
    hingeY=Lift.railY;
    subKeel=Lift.piccardKeel;
    davitReach=Lift.reach;
    tipZ=Lift.tipZ;
    bridleHeight=Lift.bridleHeight;
  end Layout;

  function stroke "Scalar channel of the physical davit trajectory"
    input Real level;
    input Integer channel;
    output Real y;
  protected
    Real m[6];
  algorithm
    m:=Lift.motion(level);
    y:=m[channel];
  end stroke;

  model Mechanism "Unstretched cable and pickup position relative to the carrier"
    input Real level;
    output Real padX,padY,padZ,slew,paid,dx,dy,dz;
  protected
    Real angular;
  equation
    slew=stroke(level,1);
    padZ=stroke(level,2)-Lift.bridleHeight;
    paid=stroke(level,3);
    angular=stroke(level,4);
    dz=stroke(level,5);
    padX=Lift.mountX-Lift.reach*sin(slew);
    padY=Lift.railY+Lift.reach*cos(slew);
    dx=-Lift.reach*cos(slew)*angular;
    dy=-Lift.reach*sin(slew)*angular;
  end Mechanism;

  model Travel "Move to the end stop without crossing it while awaiting the next owner report"
    input Real previous,goal,elapsed;
    output Real level,rate;
  protected
    Real delta,direction;
  equation
    delta=goal-previous;
    direction=noEvent(if delta>0 then 1 elseif delta<0 then -1 else 0);
    level=previous+direction*min(abs(delta),max(0,elapsed)/Lift.cycleSeconds);
    rate=noEvent(if level<goal then 1 elseif level>goal then -1 else 0)/Lift.cycleSeconds;
  end Travel;

  model Frame "ZYX rotation, forward-port-up to ENU"
    input Real yaw,heel,pitch;
    output Real fx,fy,fz,px,py,pz,nx,ny,nz;
  protected
    Real cy,sy,cp,sp,cr,sr;
  equation
    cy=cos(yaw);
    sy=sin(yaw);
    cp=cos(pitch);
    sp=sin(pitch);
    cr=cos(heel);
    sr=sin(heel);
    fx=cy*cp;
    fy=sy*cp;
    fz=-sp;
    px=cy*sp*sr-sy*cr;
    py=sy*sp*sr+cy*cr;
    pz=cp*sr;
    nx=cy*sp*cr+sy*sr;
    ny=sy*sp*cr-cy*sr;
    nz=cp*cr;
  end Frame;

  model Pose "Nominal hook position and release velocity in ENU"
    input Real east,north,height,yaw,heel,pitch,wx,wy,wz,vx,vy,vz,level,rate;
    output Real x,y,z,fx,fy,fz,nx,ny,nz,ve,vn,vu;
  protected
    Frame f(yaw=yaw,heel=heel,pitch=pitch);
    Mechanism m(level=level);
    Real dx,dy,dz;
  equation
    fx=f.fx;
    fy=f.fy;
    fz=f.fz;
    nx=f.nx;
    ny=f.ny;
    nz=f.nz;
    dx=fx*m.padX+f.px*m.padY+nx*m.padZ;
    dy=fy*m.padX+f.py*m.padY+ny*m.padZ;
    dz=fz*m.padX+f.pz*m.padY+nz*m.padZ;
    x=east+dx;
    y=north+dy;
    z=height+dz;
    ve=vx+wy*dz-wz*dy+rate*(fx*m.dx+f.px*m.dy+nx*m.dz);
    vn=vy+wz*dx-wx*dz+rate*(fy*m.dx+f.py*m.dy+ny*m.dz);
    vu=vz+wx*dy-wy*dx+rate*(fz*m.dx+f.pz*m.dy+nz*m.dz);
  end Pose;

  model Magnet "Offset and normal alignment of the steel frame plate in the carrier frame"
    input Real yaw,heel,pitch,sx,sy,sz,ux,uy,uz,hx,hy,hz,nx,ny,nz;
    output Real x,y,z,facing;
  protected
    Frame f(yaw=yaw,heel=heel,pitch=pitch);
    Real dx,dy,dz;
  equation
    dx=sx-hx+Lift.bridleHeight*(ux-nx);
    dy=sy-hy+Lift.bridleHeight*(uy-ny);
    dz=sz-hz+Lift.bridleHeight*(uz-nz);
    x=f.fx*dx+f.fy*dy+f.fz*dz;
    y=f.px*dx+f.py*dy+f.pz*dz;
    z=f.nx*dx+f.ny*dy+f.nz*dz;
    facing=ux*nx+uy*ny+uz*nz;
  end Magnet;

  model Capture "Swept crossing of the narrow magnetic pickup gap"
    input Real x0,y0,z0,x1,y1,z1,facing;
    output Real caught;
  protected
    Real t,x,y;
  equation
    t=noEvent(if z0>z1 then max(0,min(1,z0/max(1e-30,z0-z1))) else 1);
    x=x0+t*(x1-x0);
    y=y0+t*(y1-y0);
    caught=noEvent(if facing>=.90 and z0>=-.025 and z1<=.025 and x^2+y^2<=.065^2 then 1 else 0);
  end Capture;

  model Rotation "Current carrier rotation times inverse of the observed carrier rotation"
    input Real yaw,heel,pitch,x,y,z,w;
    output Real qx,qy,qz,qw;
  protected
    SceneFrame.Attitude a(roll=heel,pitch=pitch,yaw=yaw);
  equation
    qx=x*a.w-w*a.x-y*a.z+z*a.y;
    qy=y*a.w-w*a.y-z*a.x+x*a.z;
    qz=z*a.w-w*a.z-x*a.y+y*a.x;
    qw=w*a.w+x*a.x+y*a.y+z*a.z;
  end Rotation;

  model Transform "Express a measured displacement or direction in the current carrier frame"
    input Real qx,qy,qz,qw,east,north,height,ox,oy,oz;
    output Real x,y,z;
  protected
    Real dx,dy,dz,tx,ty,tz;
  equation
    dx=east-ox;
    dy=north-oy;
    dz=height-oz;
    tx=2*(qy*dz-qz*dy);
    ty=2*(qz*dx-qx*dz);
    tz=2*(qx*dy-qy*dx);
    x=dx+qw*tx+qy*tz-qz*ty;
    y=dy+qw*ty+qz*tx-qx*tz;
    z=dz+qw*tz+qx*ty-qy*tx;
  end Transform;

  model Rider "Change of carrier twist at the suspended mass, retaining measured swing"
    input Real ox,oy,oz,dx,dy,dz,vx,vy,vz,wx,wy,wz;
    input Real nowVx,nowVy,nowVz,nowWx,nowWy,nowWz,oldVx,oldVy,oldVz,oldWx,oldWy,oldWz;
    output Real x,y,z,ve,vn,vu,we,wn,wu;
  protected
    Real sx,sy,sz;
  equation
    x=ox+dx;
    y=oy+dy;
    z=oz+dz;
    sx=nowWx-oldWx;
    sy=nowWy-oldWy;
    sz=nowWz-oldWz;
    we=wx+sx;
    wn=wy+sy;
    wu=wz+sz;
    ve=vx+(nowVx-oldVx)+(sy*dz-sz*dy);
    vn=vy+(nowVy-oldVy)+(sz*dx-sx*dz);
    vu=vz+(nowVz-oldVz)+(sx*dy-sy*dx);
  end Rider;

  model Port "Left axis completing the forward and up vectors of the measured frame"
    input Real fx,fy,fz,nx,ny,nz;
    output Real x,y,z;
  equation
    x=ny*fz-nz*fy;
    y=nz*fx-nx*fz;
    z=nx*fy-ny*fx;
  end Port;
  annotation(Documentation(info="<html>
<p>Use the carrier datum for all elevations in <code>Layout</code>. The mount and rail
positions come from the port lift geometry. Apply the carrier motion once when placing the
suspended frame in world coordinates.</p>
</html>"));
end HoistView;
