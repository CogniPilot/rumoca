// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package IslandContact "Local obstacle packets and tangent planes for walking on the island"
  import C=Rumoca.Collision;
  constant Real cell=.35,reach=.8;
  constant Real guardMargin=.4;
  constant Real curb=.085,thickness=.045;

  model Layout "The Microduck contact solver owns the packet capacity"
    output Real slots,curbHeight,curbThickness,segments,levels,limit;
  equation
    slots=RumPakStd.Entities.Microduck.ObstacleContact.slots;
    curbHeight=curb;
    curbThickness=thickness;
    segments=8;
    levels=3;
    limit=.32;
  end Layout;

  function halfExtent
    input Real row[7];
    input Integer i;
    output Real value;
  protected
    Real extents[3];
  algorithm
    extents:=C.yawBoxHalfBounds(row);
    value:=extents[i];
  end halfExtent;

  function bound
    input Real row[7];
    input Integer i;
    output Real value;
  protected
    Real extents[6];
  algorithm
    extents:=C.capsuleAabb(row);
    value:=extents[i];
  end bound;

  model BoxBounds "Reuse the articulated plant's world bounds for each obstacle"
    input Real x,y,z,a,b,c,d;
    output Real x0,y0,z0,x1,y1,z1;
  protected
    Real dx,dy;
  equation
    dx=halfExtent({x,y,z,a,b,c,d},1);
    dy=halfExtent({x,y,z,a,b,c,d},2);
    x0=x-dx;
    y0=y-dy;
    z0=z-c;
    x1=x+dx;
    y1=y+dy;
    z1=z+c;
  end BoxBounds;

  model CapsuleBounds "Reuse the articulated plant's world bounds for each obstacle"
    input Real x,y,z,a,b,c,d;
    output Real x0,y0,z0,x1,y1,z1;
  equation
    x0=bound({x,y,z,a,b,c,d},1);
    y0=bound({x,y,z,a,b,c,d},2);
    z0=bound({x,y,z,a,b,c,d},3);
    x1=bound({x,y,z,a,b,c,d},4);
    y1=bound({x,y,z,a,b,c,d},5);
    z1=bound({x,y,z,a,b,c,d},6);
  end CapsuleBounds;

  model Cell
    input Real east,north,height;
    output Real x,y,z;
  equation
    x=(noEvent(floor(east/cell))+.5)*cell;
    y=(noEvent(floor(north/cell))+.5)*cell;
    z=(noEvent(floor(height/cell))+.5)*cell;
  end Cell;

  model Nearby "Rank static candidates about the cached cell centre"
    input Real x,y,z,x0,y0,z0,x1,y1,z1;
    output Real distanceSquared,visible;
  equation
    distanceSquared=max(0,max(x0-x,x-x1))^2+max(0,max(y0-y,y-y1))^2+max(0,max(z0-z,z-z1))^2;
    visible=noEvent(if distanceSquared<reach^2 then 1 else 0);
  end Nearby;

  model Relative "Translate both ends of a capsule, but only the centre of a box"
    input Real capsule,ox,oy,oz,ax,ay,az,bx,by,bz;
    output Real x,y,z,u,v,w;
  equation
    x=ax-ox;
    y=ay-oy;
    z=az-oz;
    u=bx-capsule*ox;
    v=by-capsule*oy;
    w=bz-capsule*oz;
  end Relative;

  model Capsule "Rank moving links at the receiver and sample guard contact planes"
    input Real x,y,z,ax,ay,az,bx,by,bz,radius,limit;
    output Real distanceSquared,gap,hit,nx,ny,nz;
  protected
    Real dx,dy,dz,t,u,v,w,length;
  equation
    dx=bx-ax;
    dy=by-ay;
    dz=bz-az;
    t=min(1,max(0,((x-ax)*dx+(y-ay)*dy+(z-az)*dz)/max(1e-30,dx^2+dy^2+dz^2)));
    u=x-ax-dx*t;
    v=y-ay-dy*t;
    w=z-az-dz*t;
    length=sqrt(u^2+v^2+w^2);
    gap=length-radius;
    distanceSquared=max(0,gap)^2;
    hit=noEvent(if length>=1e-7 and gap<limit then 1 else 0);
    nx=u/max(1e-7,length);
    ny=v/max(1e-7,length);
    nz=w/max(1e-7,length);
  end Capsule;

  model Wall "Choose the nearest box face in local coordinates, breaking ties in axis order"
    input Real x,y,z,cx,cy,cz,width,depth,height,yaw,limit;
    output Real gap,hit,nx,ny,nz;
  protected
    Real dx,dy,dz,c,s,u,v,a,b,h,sx,sy;
  equation
    dx=x-cx;
    dy=y-cy;
    dz=z-cz;
    c=cos(yaw);
    s=sin(yaw);
    u=c*dx+s*dy;
    v=c*dy-s*dx;
    a=abs(u)-width;
    b=abs(v)-depth;
    h=abs(dz)-height;
    gap=max(a,max(b,h));
    hit=noEvent(if abs(dx)<=width+depth+limit and abs(dy)<=width+depth+limit and gap<limit then 1 else 0);
    sx=noEvent(if a>=gap then (if u>0 then 1 elseif u<0 then -1 else 0) else 0);
    sy=noEvent(if a<gap and b>=gap then (if v>0 then 1 elseif v<0 then -1 else 0) else 0);
    nx=c*sx-s*sy;
    ny=s*sx+c*sy;
    nz=noEvent(if a<gap and b<gap then (if dz>0 then 1 elseif dz<0 then -1 else 0) else 0);
  end Wall;

  model Index "Conservative bounds in the metre grid used by the plane sampler"
    input Real x,y,u,v;
    output Real i,j,i0,j0,i1,j1;
  equation
    i=noEvent(floor(x));
    j=noEvent(floor(y));
    i0=noEvent(floor(min(x,u)-guardMargin));
    j0=noEvent(floor(min(y,v)-guardMargin));
    i1=noEvent(floor(max(x,u)+guardMargin));
    j1=noEvent(floor(max(y,v)+guardMargin));
  end Index;

  model Guard "A vertical post or the upper edge of a toe board as a capsule"
    input Real post,x,y,z,hx,hy,hz,yaw;
    output Real ax,ay,az,bx,by,bz,radius;
  protected
    Real dx,dy;
  equation
    dx=(1-post)*hx*cos(yaw);
    dy=(1-post)*hx*sin(yaw);
    ax=x-dx;
    ay=y-dy;
    az=noEvent(if post>0 then z-hz else z+hz-hy);
    bx=x+dx;
    by=y+dy;
    bz=noEvent(if post>0 then z+hz else az);
    radius=noEvent(if post>0 then hx else hy);
  end Guard;

  model Edge "Kickboard box, run length and endpoints of an inset timber"
    input Real ax,ay,az,bx,by,bz;
    output Real x,y,z,hx,hy,hz,yaw,length,px,py,pz,qx,qy,qz;
  protected
    Real dx,dy,dz,trim;
  equation
    dx=bx-ax;
    dy=by-ay;
    dz=bz-az;
    length=sqrt(dx^2+dy^2);
    x=(ax+bx)/2;
    y=(ay+by)/2;
    z=(az+bz+curb)/2;
    hx=length/2+.003;
    hy=thickness/2;
    hz=(curb+abs(dz))/2;
    yaw=atan2(dy,dx);
    trim=.05/max(1e-12,max(abs(dx),abs(dy)));
    px=ax+trim*dx;
    py=ay+trim*dy;
    pz=az+trim*dz;
    qx=ax+(1-trim)*dx;
    qy=ay+(1-trim)*dy;
    qz=az+(1-trim)*dz;
  end Edge;

  model Curb "Centre a collision capsule on the inset timber"
    input Real az,bz;
    output Real pz,qz,radius;
  equation
    radius=curb/2;
    pz=az+radius;
    qz=bz+radius;
  end Curb;

  model Solid "Bottom face of a solid below a surveyed top corner"
    input Real z,depth;
    output Real bottom;
  equation
    bottom=z-depth;
  end Solid;

  model Clearance "Only a guard closer than the ground can replace its tangent plane"
    input Real groundGap;
    output Real limit;
  protected
    Layout layout;
  equation
    limit=min(layout.limit,groundGap);
  end Clearance;

  model Post
    input Real deck,ground;
    output Real center,half,width;
  protected
    Real bottom,top;
  equation
    bottom=min(deck-.12,ground-.1);
    top=deck+1.11;
    center=(bottom+top)/2;
    half=(top-bottom)/2;
    width=.05;
  end Post;

  model Bay "Evenly spaced guard posts along a polyline"
    input Real total,index;
    output Real count,distance;
  equation
    count=-noEvent(floor(-total/1.55));
    distance=total*(index/max(1,count));
  end Bay;

  model Point
    input Real distance,startDistance,endDistance,ax,ay,az,bx,by,bz;
    output Real x,y,z;
  protected
    Real t;
  equation
    t=(distance-startDistance)/max(1e-12,endDistance-startDistance);
    x=ax+t*(bx-ax);
    y=ay+t*(by-ay);
    z=az+t*(bz-az);
  end Point;

  model Rope "Eight consecutive contact capsules follow the sagging line between posts"
    input Real ax,ay,az,bx,by,bz,level,index;
    output Real x,y,z,radius;
  protected
    Layout layout;
    Real t,sag,height;
  equation
    t=index/layout.segments;
    sag=.038*((bx-ax)^2+(by-ay)^2);
    height=noEvent(if level<1 then .24 elseif level<2 then .61 else 1.02);
    x=ax+t*(bx-ax);
    y=ay+t*(by-ay);
    z=az+t*(bz-az)+(height-4*sag*t*(1-t));
    radius=.018;
  end Rope;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.IslandContact.Cell\">Cell</a> maps an
east, north, up position to the centre of a 0.35 m cell.
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.IslandContact.Nearby\">Nearby</a>
measures the squared distance from that centre to an obstacle's bounds. A distance
below 0.8 m selects a candidate for a closer test.</p>
<p>When changing the local origin,
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.IslandContact.Relative\">Relative</a>
translates both capsule endpoints. For a box only the centre moves because its half
extents describe lengths.</p>
</html>"));
end IslandContact;
