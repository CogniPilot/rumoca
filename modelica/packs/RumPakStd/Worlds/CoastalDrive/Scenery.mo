// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.CoastalDrive;
package Scenery "Tile authoring in the surface renderer frame, east/up/south metres"
  import City=RumPakStd.Worlds.City.Layout;
  constant Real pi=3.141592653589793;
  constant Real coarse=8 "Subdivisions shared by both levels along a tile boundary";

  model Palm "The two levels share a root, crown and lean, with coarser distant foliage"
    input Real x,y,z,height,variant,near;
    output Real root,cx,cy,cz,dx,dz,heading,scale,sides,rings,fronds,steps;
  protected
    Real lean;
  equation
    lean=.45+.8*variant;
    heading=variant*26.71;
    dx=lean*cos(heading);
    dz=lean*sin(heading);
    root=y-.08;
    cx=x+dx;
    cy=root+height;
    cz=z+dz;
    scale=(height/7)^.62;
    sides=noEvent(if near>.5 then 9 else 6);
    rings=noEvent(if near>.5 then -floor(-height*5) else 7);
    fronds=noEvent(if near>.5 then 16 else 10);
    steps=noEvent(if near>.5 then 12 else 5);
  end Palm;

  model Stem "Taper and leaf scars on the quadratic trunk"
    input Real east,root,south,height,dx,dz,rings,sides,row,column;
    output Real x,y,z,shade;
  protected
    Real u,angle,scar,radius;
  equation
    u=row/rings;
    angle=column*(2*pi)/sides;
    scar=noEvent(if row-3*floor(row/3)<.5 then 1 else 0);
    radius=(.135+height*.012)*(1-.42*u+.55*exp(-24*u))*(1+.075*scar);
    x=east+dx*u*u+radius*cos(angle);
    y=root+height*u;
    z=south+dz*u*u+radius*sin(angle);
    shade=(1-.20*scar)+.09*sin(angle*3.2+row);
  end Stem;

  model Frond "Golden-angle spacing of the leaf axes, growing longer toward the skirt"
    input Real heading,scale,fronds,index;
    output Real dx,dz,layer,length,width,tint;
  protected
    Real angle;
  equation
    angle=heading+index*2.39996;
    dx=cos(angle);
    dz=sin(angle);
    layer=index/fronds;
    length=(1.9+1.25*layer)*scale;
    width=(.29+.17*layer)*scale;
    tint=.13+.55*layer;
  end Frond;

  model Leaf "Arched centreline with a narrow midrib or a distant silhouette"
    input Real cx,cy,cz,dx,dz,layer,length,width,steps,index,near;
    output Real x,y,z,span,leftX,leftZ,rightX,rightZ,leaflets;
  protected
    Real t,edge;
  equation
    t=index/steps;
    x=cx+dx*(length*t);
    y=cy+((1-.59*layer)*sin(pi*.82*t)-1.60*layer*t*t*t);
    z=cz+dz*(length*t);
    span=width*(.27+.73*sin(pi*t))*(1-t)^.6;
    edge=noEvent(if near>.5 then .012 else span);
    leftX=x+dz*edge;
    leftZ=z-dx*edge;
    rightX=x-dz*edge;
    rightZ=z+dx*edge;
    leaflets=noEvent(if near>.5 and index<steps then 1 else 0);
  end Leaf;

  model Blade "A swept and drooping leaflet attached on either side of the midrib"
    input Real x,y,z,dx,dz,span,side;
    output Real footX,footZ,midX,midY,midZ,tipX,tipY,tipZ;
  equation
    footX=x+dx*.10;
    footZ=z+dz*.10;
    tipX=footX-dz*(side*span)+dx*.17;
    tipZ=footZ+dx*(side*span)+dz*.17;
    tipY=y-.58*span;
    midX=x+(tipX-x)*.44+dx*.09;
    midY=y+(tipY-y)*.44;
    midZ=z+(tipZ-z)*.44+dz*.09;
  end Blade;

  function variation "Stable spatial variation independent of tile and mesh detail"
    input Real x,z;
    output Real sampleValue;
  protected
    Real value;
  algorithm
    value:=sin(x*127.1+z*311.7)*43758.5453;
    sampleValue:=value-floor(value);
  end variation;

  model District "City junction and the surrounding office corridor"
    output Real avenueHalfSpan,sideStreetHalfSpan,west,east,south,north,spacingX,spacingZ;
  equation
    avenueHalfSpan=City.avenueHalfSpan;
    sideStreetHalfSpan=City.sideStreetHalfSpan;
    west=-262;
    east=-84;
    south=95;
    north=-103;
    spacingX=27;
    spacingZ=32;
  end District;

  model Buildings "Office shell and facade grid relative to sampled road elevation"
    input Real x,y,z;
    output Real w,h,d,center,finish,top,capWidth,capHeight,capDepth;
    output Real firstFloor,limitFloor,pitchFloor,firstBay,limitBay,pitchBay;
  equation
    h=15+36*variation(x,z)+25*variation(z,x);
    w=15+9*variation(x+1,z);
    d=17+5*variation(x,z-1);
    center=y+h/2;
    finish=noEvent(floor(variation(x,z+2)*4));
    top=y+h;
    capWidth=w+.65;
    capHeight=.53;
    capDepth=d+.65;
    firstFloor=4;
    limitFloor=h-2;
    pitchFloor=3.6;
    firstBay=-w/2+2;
    limitBay=w/2-1;
    pitchBay=3;
  end Buildings;

  model Window "Facing and side panes share a bay and lighting state"
    input Real x,y,z,w,d,storey,bay;
    output Real lit,frontX,frontZ,sideX,sideZ,center,width,height,thickness;
  equation
    lit=noEvent(if variation(x+bay,storey+z)>.61 then 1 else 0);
    width=1.8;
    height=1.65;
    thickness=.03;
    frontX=x+bay;
    frontZ=z+d/2+thickness/2;
    sideX=x+w/2+thickness/2;
    sideZ=z+bay;
    center=y+storey;
  end Window;

  model Plots "Half-open tile bounds aligned to one global planting lattice"
    input Real minX,minZ;
    output Real x0,z0,dx,dz;
  equation
    dx=17;
    dz=19;
    x0=-noEvent(floor(-minX/dx))*dx;
    z0=-noEvent(floor(-minZ/dz))*dz;
  end Plots;

  model Parcel "Hillside development and a sheltered palm belt above the waterline"
    input Real x,z,shore;
    output Real house,palm,variant,height;
  equation
    variant=variation(x,z);
    house=noEvent(if x< -94 and x> -234 and z< -478 and z> -756 and variant>.30 then 1 else 0);
    palm=noEvent(if x>shore-Layout.beachWidth and x<shore-11 and -z>640 and variant>.40 then 1 else 0);
    height=4.3+3.9*variant;
  end Parcel;

  model Clearance "Leave twelve metres around the hillside route"
    input Real x,z,px,pz;
    output Real clear;
  equation
    clear=noEvent(if (px-x)^2+(pz-z)^2>12^2 then 1 else 0);
  end Clearance;

  model Cottage "Hillside home and a four-sided hipped roof"
    input Real x,y,z,variant;
    output Real w,h,d,center,finish,roofRadius,roofHeight,roofTurn,roofScale,roofY;
    output Real windowX,windowY,windowZ,windowWidth,windowHeight,windowDepth;
  equation
    w=7+variant*3;
    h=3.1+variant*.5;
    d=8;
    center=y+h/2;
    finish=noEvent(floor(variation(x,z+2)*4));
    roofRadius=sqrt(.5)*w;
    roofHeight=2.2;
    roofTurn=pi/4;
    roofScale=d/w;
    roofY=y+h+.9;
    windowX=w*.26;
    windowY=y+1.6;
    windowZ=z+d/2+.017;
    windowWidth=1.6;
    windowHeight=1.25;
    windowDepth=.035;
  end Cottage;

  model Soil "Terrain surface below the road and the rising tide line"
    input Real x,z,shore,elevation;
    output Real y,beach,submerged,shade;
  equation
    beach=max(0,min(1,(x-shore+30)/19));
    submerged=max(0,min(1,(x-shore)/15));
    shade=.91+.16*variation(x,z);
    y=elevation-noEvent(if abs(x)<=City.avenueHalfSpan and abs(z)<=City.sideStreetHalfSpan then .22 else .015);
  end Soil;

  model SurfaceTile "Sample coordinates and the shared coarse edge lattice"
    input Real minX,minZ,size,near,row,column;
    output Real pieces,x,z,edge,side,run,fixed,first,last;
  protected
    Real stride;
  equation
    pieces=noEvent(if near>.5 then 24 else coarse);
    x=minX+column*size/pieces;
    z=minZ+row*size/pieces;
    side=noEvent(if row>.5 and row<pieces-.5 then 1 else 0);
    edge=noEvent(if near>.5 and (side<.5 or column<.5 or column>pieces-.5) then 1 else 0);
    run=noEvent(if side>.5 then z else x);
    fixed=noEvent(if side>.5 then x else z);
    stride=size/coarse;
    first=noEvent(floor(run/stride))*stride;
    last=first+stride;
  end SurfaceTile;

  model Boundary "Interpolate each fine boundary channel on the coarse terrain triangle edge"
    input Real a,b,run,first,last;
    output Real value;
  equation
    value=a+(b-a)*(run-first)/(last-first);
  end Boundary;

  model SurfMesh "Mesh subdivisions along and across the shore, from distant to near"
    parameter Integer water[3,2]={{8,8},{32,22},{96,38}};
    parameter Integer wash[3,2]={{1,1},{24,12},{96,24}};
    parameter Integer curl[3,2]={{1,1},{32,16},{144,36}};
    parameter Integer offshore[2]={12,10};
    parameter Real innerEdge=-2,outerEdge=26 "Distance from the moving waterline in metres";
    parameter Integer dropsPerMetre=9,seed=8309;
    annotation(Documentation(info="<html><p>Each row describes one shoreline detail level. The inshore mesh overlaps the beach at low tide. Its outer edge meets the coarse offshore mesh, which stays fixed as the observer moves.</p></html>"));
  end SurfMesh;

  model SurfExtent "Cover whole tiles with sections aligned to a common northing"
    input Real firstRow,lastRow,size,length_m,dropsPerMetre;
    output Real south,north,drops;
  equation
    south=noEvent(floor(-(lastRow+.5)*size/length_m))*length_m;
    north=-noEvent(floor((firstRow-.5)*size/length_m))*length_m;
    drops=length_m*dropsPerMetre;
  end SurfExtent;

  model Shoreline "Tiles plus a half-tile of shoreline samples beyond each end"
    input Real firstRow,lastRow,size;
    output Real start,step,count;
  protected
    Real finish;
  equation
    start=-(lastRow+.5)*size-size/2;
    finish=-(firstRow-.5)*size+size/2;
    step=2;
    count=1-noEvent(floor((start-finish)/step));
  end Shoreline;

  model Footprint "World-space tile bounds, with the downtown inset at the origin"
    input Real column,row,size;
    output Real minX,minZ,maxX,maxZ,urban;
  equation
    minX=(column-.5)*size;
    minZ=(row-.5)*size;
    maxX=minX+size;
    maxZ=minZ+size;
    urban=noEvent(if abs(column)<.5 and abs(row)<.5 then 1 else 0);
  end Footprint;

  model RoadPlan "Approximate arc length before choosing a fixed sampling density"
    input Real length;
    output Real probes,count,dashStride;
  equation
    probes=200;
    count=max(1,-noEvent(floor(-length/2.7)));
    dashStride=4;
  end RoadPlan;

  model RoadFrame "Use a clipped centred tangent on an open route"
    input Real index,count;
    output Real t,beforeT,afterT;
  equation
    t=index/count;
    beforeT=max(0,t-.0001);
    afterT=min(1,t+.0001);
  end RoadFrame;

  model RoadKnot "Four neighbouring knots for a sample of an open track"
    input Real t,count;
    output Real first,left,right,last,firstLeg,terminalLeg,u;
  protected
    Real p;
  equation
    p=t*(count-1);
    left=min(count-2,noEvent(floor(p)));
    right=left+1;
    first=max(0,left-1);
    last=min(count-1,right+1);
    firstLeg=noEvent(if left<.5 then 1 else 0);
    terminalLeg=noEvent(if right>count-1.5 then 1 else 0);
    u=p-left;
  end RoadKnot;

  function interpolate "Cubic Hermite segment with nonuniform Catmull-Rom derivatives"
    input Real a,b,c,d,h0,h1,h2,u;
    output Real value;
  protected
    Real s0,s1,c2,c3;
  algorithm
    s0:=((b-a)/h0-(c-a)/(h0+h1)+(c-b)/h1)*h1;
    s1:=((c-b)/h1-(d-b)/(h1+h2)+(d-c)/h2)*h1;
    c2:=-3*b+3*c-2*s0-s1;
    c3:=2*b-2*c+s0+s1;
    value:=b+s0*u+c2*(u*u)+c3*((u*u)*u);
  end interpolate;

  model RoadPoint "Centripetal track through authored east/south controls with linear width"
    input Real ax,az,bx,bz,cx,cz,dx,dz,leftWidth,rightWidth,firstLeg,terminalLeg,u;
    output Real x,z,width,divided;
  protected
    Real x0,z0,x3,z3,h0,h1,h2,d0,d1,d2;
  equation
    x0=noEvent(if firstLeg>.5 then (bx-cx)+bx else ax);
    z0=noEvent(if firstLeg>.5 then (bz-cz)+bz else az);
    x3=noEvent(if terminalLeg>.5 then (cx-bx)+cx else dx);
    z3=noEvent(if terminalLeg>.5 then (cz-bz)+cz else dz);
    d0=((x0-bx)^2+(z0-bz)^2)^.25;
    d1=((bx-cx)^2+(bz-cz)^2)^.25;
    d2=((cx-x3)^2+(cz-z3)^2)^.25;
    h0=noEvent(if d0<.0001 then h1 else d0);
    h1=noEvent(if d1<.0001 then 1 else d1);
    h2=noEvent(if d2<.0001 then h1 else d2);
    x=interpolate(x0,bx,cx,x3,h0,h1,h2,u);
    z=interpolate(z0,bz,cz,z3,h0,h1,h2,u);
    width=leftWidth*(1-u)+rightWidth*u;
    divided=noEvent(if width>=8 then 1 else 0);
  end RoadPoint;

  model RoadChord "Length and unit tangent of a segment in plan view"
    input Real x,z,ex,ez;
    output Real length,dx,dz;
  protected
    Real inverse;
  equation
    length=sqrt((ex-x)^2+(ez-z)^2);
    inverse=1/max(length,1e-28);
    dx=(ex-x)*inverse;
    dz=(ez-z)*inverse;
  end RoadChord;

  model RoadStrip "Shoulder, pavement, edge line, yellow centre line and extra lane dashes"
    input Real x,z,dx,dz,width,band,side;
    output Real ax,az,bx,bz,raise;
  protected
    Real center,half;
  equation
    center=noEvent(if band<1.5 then 0 elseif band<2.5 then side*(width-.25)
      elseif band<3.5 then 0 else side*width*.48);
    half=noEvent(if band<.5 then width+.8 elseif band<1.5 then width
      elseif band<2.5 then .07 elseif band<3.5 then .075 else .065);
    ax=x-dz*(center-half);
    az=z+dx*(center-half);
    bx=x-dz*(center+half);
    bz=z+dx*(center+half);
    raise=noEvent(if band<.5 then .023 elseif band<1.5 then .035 else .046);
  end RoadStrip;
  annotation(Documentation(info="<html>
<p>Tile coordinates are east, up and south in metres. To compare a vertex with
<a href=\"modelica://RumPakStd.Worlds.CoastalDrive.Layout.elevation\">elevation</a>,
pass its first coordinate and the negative of its third, then compare the result with
the second coordinate. Both detail levels use eight subdivisions along a shared
boundary.</p>
</html>"));
end Scenery;
