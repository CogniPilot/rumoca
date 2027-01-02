// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package Walkway "Survey of the extended coastal path, beach access and jetty approach"
  import Pier=Rumoca.Rendering.PierView;
  constant Real east=49.3,west=24,north=48.3,r=3.8;
  constant Real spacing=.16,origin=StartSites.boardwalkOrigin[1];

  model Plan "Deck and lighthouse survey relative to the landing-pad spur"
    input Real width,spurNorth;
    output Real half,south,front,back,left,right,rear,towerX,towerY,radius;
    output Real x0,x1,y0,y1,step,depth,pieces,exitCount,exitOffset,entryX,exitX;
  equation
    half=2*width;
    south=spurNorth+half;
    left=34;
    right=44;
    front=south+half;
    back=40.55;
    rear=46.1;
    towerX=30.8;
    towerY=42.75;
    radius=2.56;
    x0=towerX-3.25;
    x1=right+.5;
    y0=front-.5;
    y1=rear+.6;
    step=.25;
    depth=.6;
    pieces=9;
    exitCount=3;
    exitOffset=5;
    entryX=38.1;
    exitX=39.45;
  end Plan;

  model Columns
    output Real offsets[6]={-4.9,-2.96,-1.14,1.14,2.96,4.9};
  end Columns;

  model Path "Straight planks and quarter turns share the endpoint of consecutive runs"
    input Real south,piece,index;
    output Real count,x,y,nx,ny;
  protected
    Real arc,length,angle,px,py,dx,dy;
  equation
    arc=piece-2*noEvent(floor(piece/2));
    length=noEvent(if piece<1 then east-r-origin elseif piece>7 then origin-west-r
      elseif piece>3 and piece<5 then east-west-2*r else north-south-2*r);
    count=noEvent(if arc>0 then 38 else -floor(-length/spacing));
    angle=((piece-3)/2+index/max(1,count))*atan2(1,0);
    px=noEvent(if piece<1 then origin elseif piece<2 then east-r elseif piece<3 then east
      elseif piece<5 then east-r elseif piece>5 and piece<7 then west else west+r);
    py=noEvent(if piece<1 or piece>7 then south elseif piece<3 or piece>6 then south+r
      elseif piece>3 and piece<5 then north else north-r);
    dx=noEvent(if piece<1 or piece>7 then 1 elseif piece>3 and piece<5 then -1 else 0);
    dy=noEvent(if piece>1 and piece<3 then 1 elseif piece>5 and piece<7 then -1 else 0);
    nx=noEvent(if arc>0 then cos(angle) else dy);
    ny=noEvent(if arc>0 then sin(angle) else -dx);
    x=px+noEvent(if arc>0 then r*nx else dx*index*length/max(1,count));
    y=py+noEvent(if arc>0 then r*ny else dy*index*length/max(1,count));
  end Path;

  model Anchor "Squared plan distance from a path station to the desired opening"
    input Real x,y,u,v;
    output Real distance;
  equation
    distance=(u-x)^2+(v-y)^2;
  end Anchor;

  model Footing "Keep the station base below every bed sample"
    input Real lowest,ground,depth;
    output Real bed,base;
  equation
    bed=min(lowest,ground);
    base=bed-depth;
  end Footing;

  model Exit
    input Real index,south,half;
    output Real x,y;
  equation
    x=noEvent(if index<1 then 33.6 elseif index<2 then east+half else 35);
    y=noEvent(if index<1 then south-half elseif index<2 then 43 else north+half);
  end Exit;

  model Stair "Horizontal tread at the mid-height of each riser"
    input Real ax,ay,bx,by,dx,dy,z,groundA,groundB,index;
    output Real count,endAX,endAY,endBX,endBY,bottom,x0,x1,y0,y1,height,along;
  protected
    Real rise,u,v,lx,ly,hx,hy;
  equation
    bottom=(groundA+groundB)/2;
    rise=z-bottom;
    count=max(1,-noEvent(floor(-rise/spacing)));
    u=dx*4.8;
    v=dy*4.8;
    endAX=ax+u;
    endAY=ay+v;
    endBX=bx+u;
    endBY=by+v;
    lx=ax+u*index/count;
    ly=ay+v*index/count;
    hx=bx+u*(index+1)/count;
    hy=by+v*(index+1)/count;
    x0=min(lx,hx);
    x1=max(lx,hx);
    y0=min(ly,hy);
    y1=max(ly,hy);
    height=z-rise*index/count-rise/(2*count);
    along=noEvent(if abs(dx)>0 then 1 else 0);
  end Stair;

  model Ramp "Switchback landings, beach threshold and the physical jetty deck"
    input Real left,right,edge;
    output Real south,turn,beyond,beach,landing,finish,upper,lower,pier,jetty,level,panels;
  protected
    Real width;
  equation
    panels=8;
    width=right-left;
    south=edge-width;
    turn=48.15;
    beyond=turn+width;
    beach=31.15-width/2;
    landing=beach+width;
    finish=40.6;
    upper=2.57;
    lower=2.17;
    pier=Pier.panels[1,1]+.1;
    jetty=Pier.panels[1,4];
    level=Pier.panels[1,5];
  end Ramp;

  model Access "One ramp patch and the next station on each continuous handrail"
    input Real left,right,edge,high,low,top,index;
    output Real x0,x1,y0,y1,sw,se,nw,ne,along;
    output Real ax,ay,az,bx,by,bz;
  protected
    Ramp route(left=left,right=right,edge=edge);
  equation
    // The two switchback corners are level landings. At the beach the
    // inner and outer planks follow separate samples of the sand.
    x0=noEvent(if index<1 then left elseif index<2 then right elseif index<5 then route.turn
      elseif index<6 then route.finish else route.pier);
    x1=noEvent(if index<1 then right elseif index<2 then route.turn elseif index<5 then route.beyond
      elseif index<6 then route.turn else route.finish);
    y0=noEvent(if index<3 then route.south elseif index<4 then route.landing
      elseif index<7 then route.beach else route.jetty);
    y1=noEvent(if index<3 then edge elseif index<4 then route.south
      elseif index<7 then route.landing else route.beach);
    sw=noEvent(if index<2 then high elseif index<3 then route.upper
      elseif index<5 then route.lower elseif index<7 then low else route.level);
    se=noEvent(if index<1 then high elseif index<3 then route.upper
      elseif index<6 then route.lower else sw);
    nw=noEvent(if index<2 then high elseif index<4 then route.upper
      elseif index<5 then route.lower elseif index<7 then top else low);
    ne=noEvent(if index<1 then high elseif index<4 then route.upper
      elseif index<6 then route.lower else nw);
    along=noEvent(if (index>=1 and index<2) or (index>=5 and index<6) then 1 else 0);
    // The inside rail turns sooner than the outside rail. Neither rail
    // crosses the other on the narrow transverse landings.
    ax=noEvent(if index<1 then left elseif index<2 then right elseif index<4 then route.turn
      elseif index<5 then route.finish else route.pier);
    ay=noEvent(if index<3 then route.south elseif index<6 then route.landing
      elseif index<7 then route.beach else route.jetty);
    az=noEvent(if index<2 then high elseif index<3 then route.upper elseif index<4 then route.lower
      elseif index<6 then top elseif index<7 then low else route.level);
    bx=noEvent(if index<1 then route.turn elseif index<5 then route.beyond
      elseif index<6 then route.turn else route.finish);
    by=noEvent(if index<2 then edge elseif index<3 then route.south elseif index<4 then route.landing
      elseif index<7 then route.beach else route.jetty);
    bz=noEvent(if index<3 then route.upper elseif index<6 then route.lower
      elseif index<7 then low else route.level);
  end Access;

  model Patch "Bilinear plank elevation and analytic tangent slopes"
    input Real x,y,x0,x1,y0,y1,sw,se,nw,ne;
    output Real height,gx,gy;
  protected
    Real u,v;
  equation
    u=(x-x0)/(x1-x0);
    v=(y-y0)/(y1-y0);
    gx=((se-sw)*(1-v)+(ne-nw)*v)/(x1-x0);
    gy=((nw-sw)*(1-u)+(ne-se)*u)/(y1-y0);
    height=(sw*(1-u)+se*u)*(1-v)+(nw*(1-u)+ne*u)*v;
  end Patch;

  model Flight "Limit solid length for corner-based broad-phase tests and warped cross-slopes"
    input Real x0,x1,y0,y1,sw,se,nw,ne,along,step,index,a,b;
    output Real count,x,y,depth;
  protected
    Real span,limit;
  equation
    limit=noEvent(if abs(sw+ne-se-nw)<1e-8 then 7.5 else 1.6);
    span=noEvent(if along>0 then x1-x0 else y1-y0);
    count=-noEvent(floor(-span/limit));
    x=x0+(x1-x0)*noEvent(if along>0 then (index+a)/max(1,count) else a);
    y=y0+(y1-y0)*noEvent(if along>0 then b else (index+b)/max(1,count));
    depth=noEvent(if step>0 then .18 else .06);
  end Flight;

  model Chord
    input Real x,y,u,v;
    output Real span,depth;
  equation
    span=noEvent(if sqrt((x-u)^2+(y-v)^2)>(if abs(x-u)<=0 or abs(y-v)<=0 then 8 else 1.15) then 0 else 1);
    depth=.05;
  end Chord;

  model Plank "Upper corner of a yawed collision box"
    input Real x,y,z,hx,hy,hz,yaw,i,j;
    output Real east,north,height,depth;
  equation
    east=x+cos(yaw)*(i*hx)-sin(yaw)*(j*hy);
    north=y+sin(yaw)*(i*hx)+cos(yaw)*(j*hy);
    height=z+hz;
    depth=2*hz;
  end Plank;

  model Door "Remove guard segments across a doorway and locate its jambs"
    input Real x,y,left,right,back;
    output Real open,jamb;
  equation
    open=noEvent(if x>left and x<right and abs(y-back)<.3 then 1 else 0);
    jamb=noEvent(if x<=left then left else right);
  end Door;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.Walkway.Path\">Path</a> gives
positions and normals along straight runs and quarter turns. Consecutive runs share an
endpoint, so count that point once when joining the runs.</p>
<p>Use <a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.Walkway.Stair\">Stair</a> for
horizontal treads at the midpoint of each rise and
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.Walkway.Ramp\">Ramp</a> for the
switchback landings and jetty deck.</p>
</html>"));
end Walkway;
