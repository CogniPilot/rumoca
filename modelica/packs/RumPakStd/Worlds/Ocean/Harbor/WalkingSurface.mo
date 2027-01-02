// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package WalkingSurface "Walking and skating reference frames, surface selection and support planes"
  model Roof "Helipad limits shared by the contact surface and the perimeter guards"
    input Real x,y,width,length;
    output Real west,east,south,north;
  equation
    west=x-width/2;
    east=x+width/2;
    south=y-length/2;
    north=y+length/2;
  end Roof;

  model Footprint "Closed deck bounds so neighbouring planks share their edges"
    input Real x,y,west,east,south,north;
    output Real inside;
  equation
    inside=noEvent(if x>=west and x<=east and y>=south and y<=north then 1 else 0);
  end Footprint;

  model Berth "The gangway slope applies only along the centre jetty"
    import Pier=Rumoca.Rendering.PierView;
    input Real x;
    output Real inclined;
  equation
    inclined=noEvent(if x>=Pier.panels[1,1] and x<=Pier.panels[1,2] then 1 else 0);
  end Berth;

  model Segment "Centreline edge and conservative planar distance bounds"
    input Real x,y,z,bx,by,bz,half;
    output Real dx,dy,dz,squared,xMin,xMax,yMin,yMax,nx,ny;
  protected
    Real length;
  equation
    dx=bx-x;
    dy=by-y;
    dz=bz-z;
    squared=dx^2+dy^2;
    length=sqrt(max(1e-24,squared));
    nx=dy/length;
    ny=-dx/length;
    xMin=min(x,bx)-half;
    xMax=max(x,bx)+half;
    yMin=min(y,by)-half;
    yMax=max(y,by)+half;
  end Segment;

  model Section "Shared inner and outer deck edges"
    input Real x,y,nx,ny,half;
    output Real ax,ay,bx,by;
  equation
    ax=x-half*nx;
    ay=y-half*ny;
    bx=x+half*nx;
    by=y+half*ny;
  end Section;

  model Closest "Piecewise-linear height with a constant elevation beyond each endpoint"
    input Real x,y,sx,sy,z,dx,dy,dz,squared,half,nearest;
    output Real distance,height,gx,gy,hit;
  protected
    Real rx,ry,t,rate;
  equation
    rx=x-sx;
    ry=y-sy;
    t=min(1,max(0,(rx*dx+ry*dy)/max(1e-24,squared)));
    distance=(rx-t*dx)^2+(ry-t*dy)^2;
    hit=noEvent(if distance<=min(half^2,nearest) then 1 else 0);
    height=z+t*dz;
    rate=noEvent(if t>0 and t<1 then dz/max(1e-24,squared) else 0);
    gx=rate*dx;
    gy=rate*dy;
  end Closest;

  model Probe
    input Real siteX,siteY,startX,startY,top,localX,localY,localZ;
    output Real x,y,z;
  equation
    x=siteX+localX-startX;
    y=siteY+localY-startY;
    z=top+localZ;
  end Probe;

  model Start "Begin walking along the centreline, on the descending ramp, or at the fixed demonstration site"
    input Real walking,ramp,x0,y0,x1,y1,rampWest,rampSouth,rampNorth,siteX,siteY;
    output Real x,y,heading;
  equation
    x=noEvent(if walking<=0 then siteX+.7 elseif ramp>0 then rampWest+.4 else x0);
    y=noEvent(if walking<=0 then siteY+.25 elseif ramp>0 then (rampSouth+rampNorth)/2 else y0);
    heading=noEvent(if walking>0 and ramp<=0 then atan2(y1-y0,x1-x0) else 0);
  end Start;

  model DeckContact "Humanoid contacts can recover through a shallow penetration of the deck"
    input Real up,deck;
    output Real supported;
  equation
    supported=noEvent(if up>=deck-.2 then 1 else 0);
  end DeckContact;

  model Support "Use the ground below the deck when probes leave the tread"
    input Real z,support,top;
    output Real wood,height;
  equation
    wood=noEvent(if z>=support-.055 then 1 else 0);
    height=support-top;
  end Support;

  model Fall
    input Real up,clearance,walking,load;
    output Real tipped,supported;
  equation
    tipped=noEvent(if up<.5 or (clearance<.035 and walking>0) then 1 else 0);
    supported=noEvent(if clearance<.16 or load>.5 then 1 else 0);
  end Fall;

  model Equipment "Align new walk or skate links to the outgoing heading, position and clock"
    input Real x0,y0,fx0,fy0,time0,x1,y1,fx1,fy1,time1;
    output Real yaw,c,s,dx,dy,dt;
  equation
    yaw=atan2(fy0,fx0)-atan2(fy1,fx1);
    c=cos(yaw);
    s=sin(yaw);
    dx=x0-c*x1+s*y1;
    dy=y0-s*x1-c*y1;
    dt=time0-time1;
  end Equipment;

  model World "Equipment-frame point, or a free vector when the offset is zero"
    input Real c,s,dx,dy,dz,u,v,w;
    output Real x,y,z;
  equation
    x=dx+c*u-s*v;
    y=dy+s*u+c*v;
    z=dz+w;
  end World;

  model Local
    input Real c,s,dx,dy,dz,u,v,w,heading,yaw;
    output Real x,y,z,angle;
  equation
    x=c*(u-dx)+s*(v-dy);
    y=-s*(u-dx)+c*(v-dy);
    z=w-dz;
    angle=heading-yaw;
  end Local;

  model Plane "Transform a height intercept and its slope into the incoming plant"
    input Real c,s,dx,dy,dz,z,gx,gy;
    output Real x,y,intercept;
  equation
    x=c*gx+s*gy;
    y=-s*gx+c*gy;
    intercept=z+gx*dx+gy*dy-dz;
  end Plane;

  model Taxi "Height on a pitched taxi deck within its finite rectangular footprint"
    input Real x,y,cx,cy,cz,yaw,gx,gy;
    output Real inside,height;
  protected
    Real dx,dy;
  equation
    dx=x-cx;
    dy=y-cy;
    inside=noEvent(if abs(cos(yaw)*dx+sin(yaw)*dy)<=.80 and abs(-sin(yaw)*dx+cos(yaw)*dy)<=.62 then 1 else 0);
    height=cz+dx*gx+dy*gy;
  end Taxi;

  model Heading
    input Real yaw;
    output Real c,s;
  equation
    c=cos(yaw);
    s=sin(yaw);
  end Heading;

  model Ground "Signed distance of a humanoid sample to the local ground plane"
    input Real z,height,origin,gx,gy;
    output Real gap,nx,ny,nz;
  protected
    Real length;
  equation
    length=sqrt(gx^2+gy^2+1);
    gap=(z-(height-origin))/length;
    nx=-gx/length;
    ny=-gy/length;
    nz=1/length;
  end Ground;

  model Tangent "Transform the selected support into a unit plane in the walking frame"
    input Real c,s,x,y,z,nx,ny,nz,gap;
    output Real a,b,d;
  equation
    a=c*nx+s*ny;
    b=-s*nx+c*ny;
    d=gap-a*x-b*y-nz*z;
  end Tangent;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.WalkingSurface.World\">World</a> maps
points from the equipment frame. Set the three offsets to zero when rotating a free
vector. Use
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.WalkingSurface.Plane\">Plane</a> to
transform the height intercept together with the surface slopes.</p>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.WalkingSurface.Support\">Support</a>
selects the ground below when a probe leaves the wooden tread.</p>
</html>"));
end WalkingSurface;
