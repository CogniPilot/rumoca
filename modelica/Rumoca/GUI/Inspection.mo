within Rumoca.GUI;
package Inspection "Physics overlay geometry in logical screen pixels"
  model InspectionPoint "Depth clip paths but keep off-screen endpoints of crossing lines"
    input Real u,v,depth,width,height;
    output Real x,y,visible,pickable;
  equation
    x=(1+u)*width/2;
    y=(1-v)*height/2;
    visible=noEvent(if abs(depth)<=1 then 1 else 0);
    pickable=noEvent(if visible>0 and min(min(x,y),min(width-x,height-y))>=0 then 1 else 0);
    annotation(Documentation(info="<html>
<p>The origin in normalized coordinates maps to the centre of the viewport. Positive v moves
upward as pixel y decreases. A point with depth between −1 and 1 can remain visible for line
clipping even if it falls outside the selectable rectangle.</p>
</html>"));
  end InspectionPoint;

  model InspectionPath "Point and reading layout, including paths hidden from the menu"
    input Real strips,knots,readings,anchorGate;
    output Real points,coordinates,span,cells;
  equation
    points=strips*knots;
    coordinates=3*points;
    span=coordinates+readings*strips+anchorGate;
    cells=max(0,strips-1)*max(0,knots-1);
    annotation(Documentation(info="<html>
<p>Each knot occupies three coordinates. Two strips of four knots need 24 coordinates and form
three cells. The span also includes one group of readings per strip and the optional anchor
entry.</p>
</html>"));
  end InspectionPath;

  model InspectionSphere "Three great circles of a contact sphere through its current witness"
    input Real cx,cy,cz,wx,wy,wz,gap,station;
    output Real x1,y1,z1,x2,y2,z2,x3,y3,z3,count,touching;
  protected
    Real radius,angle,a,b;
  equation
    count=24;
    radius=sqrt((wx-cx)^2+(wy-cy)^2+(wz-cz)^2);
    angle=2*atan2(0,-1)*station/count;
    a=radius*cos(angle);
    b=radius*sin(angle);
    x1=cx+a;
    y1=cy+b;
    z1=cz;
    x2=cx;
    y2=cy+a;
    z2=cz+b;
    x3=cx+b;
    y3=cy;
    z3=cz+a;
    touching=noEvent(if gap<=0 then 1 else 0);
  end InspectionSphere;

  model InspectionBox "Edges of a placed collision solid in ENU, grouped by local axis"
    input Real east,north,up,hx,hy,hz,yaw,edge;
    output Real ax,ay,az,bx,by,bz,count;
  protected
    Real face,s,t,x,y,z,dx,dy,dz;
  equation
    count=12;
    face=edge-4*noEvent(floor(edge/4));
    s=2*(face-2*noEvent(floor(face/2)))-1;
    t=noEvent(if face<2 then -1 else 1);
    x=noEvent(if edge<4 then 0 else hx*s);
    y=noEvent(if edge<4 then hy*s elseif edge<8 then 0 else hy*t);
    z=noEvent(if edge<8 then hz*t else 0);
    dx=noEvent(if edge<4 then hx else 0);
    dy=noEvent(if edge>=4 and edge<8 then hy else 0);
    dz=noEvent(if edge>=8 then hz else 0);
    ax=east+cos(yaw)*(x-dx)-sin(yaw)*(y-dy);
    ay=north+sin(yaw)*(x-dx)+cos(yaw)*(y-dy);
    az=up+z-dz;
    bx=east+cos(yaw)*(x+dx)-sin(yaw)*(y+dy);
    by=north+sin(yaw)*(x+dx)+cos(yaw)*(y+dy);
    bz=up+z+dz;
  end InspectionBox;

  model InspectionRegion "Nearest loaded solids around the vehicle for the world overlay"
    input Real east,north,up,hx,hy,hz,yaw;
    input Real eyeEast,eyeNorth,eyeUp;
    output Real squaredDistance,visible,limit;
  protected
    Real x,y,dx,dy,dz;
  equation
    x=eyeEast-east;
    y=eyeNorth-north;
    dx=max(0,abs(cos(yaw)*x+sin(yaw)*y)-hx);
    dy=max(0,abs(cos(yaw)*y-sin(yaw)*x)-hy);
    dz=max(0,abs(eyeUp-up)-hz);
    squaredDistance=dx*dx+dy*dy+dz*dz;
    visible=noEvent(if squaredDistance<=60^2 then 1 else 0);
    limit=256;
  end InspectionRegion;

  model InspectionStrip "A vector has one selectable root. Grid interiors mark sail battens."
    input Real row,rows,knots,grid,vectors,water;
    output Real first,last,stations,arrow,stripe,stroke,edge;
  protected
    Real batten;
  equation
    first=row*knots;
    last=first+knots-1;
    stations=noEvent(if vectors>0 then min(1,knots) else knots);
    arrow=noEvent(if vectors>0 and knots>=2 then 1 else 0);
    batten=noEvent(if water<1 and grid>0 and row>0 and row<rows-1 then 1 else 0);
    stripe=noEvent(if grid>0 then batten else row-2*floor(row/2));
    edge=noEvent(if water>0 then 1 else 1.65);
    stroke=noEvent(if grid<1 then 2.2 else if batten>0 then 2.1 else edge);
  end InspectionStrip;

  model InspectionWake "Distinguish contour segments from signed wake sources"
    input Real ax,ay,bx,by,value,contours;
    output Real x,y,radius,stroke,positive;
  equation
    x=(ax+bx)/2;
    y=(ay+by)/2;
    radius=noEvent(if contours>0 then 0 else 2.3);
    stroke=noEvent(if contours>0 then 1.6 else 2);
    positive=noEvent(if value>0 then 1 else 0);
  end InspectionWake;

  model InspectionArrow "Two offsets from the vector tip, including a safe zero-length case"
    input Real dx,dy;
    output Real visible,leftX,leftY,rightX,rightY;
  protected
    Real length,factor,backX,backY;
  equation
    length=sqrt(dx*dx+dy*dy);
    visible=noEvent(if length>=3 then 1 else 0);
    factor=-min(0.65,11/max(1,length));
    backX=factor*dx;
    backY=factor*dy;
    leftX=backX-0.48*backY;
    leftY=backY+0.48*backX;
    rightX=backX+0.48*backY;
    rightY=backY-0.48*backX;
  end InspectionArrow;

  model InspectionTip "Canvas vertices for the same arrowhead used in the native overlay"
    input Real ax,ay,bx,by;
    output Real visible,leftX,leftY,rightX,rightY;
  protected
    InspectionArrow tip(dx=bx-ax,dy=by-ay);
  equation
    visible=tip.visible;
    leftX=bx+tip.leftX;
    leftY=by+tip.leftY;
    rightX=bx+tip.rightX;
    rightY=by+tip.rightY;
  end InspectionTip;

  model InspectionMarker "Selected and hovered points stand out from alternating vector rows"
    input Real row,grid,selected,hovered;
    output Real highlight,stripe,radius,edge;
  equation
    highlight=noEvent(if selected>0 or hovered>0 then 1 else 0);
    stripe=noEvent(if grid>0 then 0 else row-2*floor(row/2));
    radius=noEvent(if highlight>0 then 5 else 2.35);
    edge=1;
  end InspectionMarker;

  model InspectionHit "The first of equally close points wins. A negative best means no hit yet."
    input Real dx,dy,best;
    output Real distance,hit,closer,tap;
  equation
    distance=sqrt(dx*dx+dy*dy);
    hit=noEvent(if distance<14 then 1 else 0);
    closer=noEvent(if hit>0 and (best<0 or distance<best) then 1 else 0);
    tap=noEvent(if distance<6 then 1 else 0);
  end InspectionHit;

  model InspectionCycle "Nearest first, then other overlapping parts in stream order, then clear"
    input Real best,distance,index,nearest,previous,priorDistance,pending;
    output Real rank,take;
  protected
    Real priorRank;
  equation
    rank=noEvent(if abs(index-nearest)<0.5 then 0 else index+1);
    priorRank=noEvent(if previous<0 or priorDistance>=best+4 then -1
      else if abs(previous-nearest)<0.5 then 0 else previous+1);
    take=noEvent(if distance<best+4 and rank>priorRank and (pending<0 or rank<pending)
      then 1 else 0);
  end InspectionCycle;
  model InspectionTag "Try the two upper corners, then the lower pair, in viewport coordinates"
    input Real x,y,width,height,textWidth,index;
    output Real u,v,w,h,lineX,lineY,inside,more,centerX,centerY,bar;
  equation
    w=textWidth+14;
    h=21;
    bar=2.5;
    u=noEvent(if index<1 or (index>=2 and index<3) then x+9 else x-w-9);
    v=noEvent(if index<2 then y-h-5 else y+5);
    centerX=u+w/2;
    centerY=v+h/2;
    lineX=max(u,min(u+w,x));
    lineY=max(v,min(v+h,y));
    inside=noEvent(if min(min(x,y),min(width-x,height-y))>=0 and
        min(min(u,v),min(width-u-w,height-v-h))>=2 then 1 else 0);
    more=noEvent(if index<3 then 1 else 0);
  end InspectionTag;

  model InspectionSpace "Keep three pixels clear of earlier captions"
    input Real x,y,w,h,u,v,a,b;
    output Real clear;
  equation
    clear=noEvent(if max(max(u-x-w,x-u-a),max(v-y-h,y-v-b))>=3 then 1 else 0);
  end InspectionSpace;

  model InspectionLegend "Keep the wake scale and its swatches inside narrow viewports"
    input Real width,index,count;
    output Real x,y,w,h,center,swatch,titleY,swatchY,maxText,visible;
  equation
    w=max(0,min(266,width-16));
    h=55;
    x=width-w-8;
    y=12;
    center=x+w/2;
    swatch=x+w*(index+0.5)/max(1,count);
    titleY=y+16;
    swatchY=y+38;
    maxText=w-16;
    visible=noEvent(if maxText>0 and count>0 then 1 else 0);
  end InspectionLegend;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.GUI.Inspection.InspectionPoint\">InspectionPoint</a> to
project normalized coordinates to logical pixels. A path may cross the viewport while both
endpoints are off screen. Keep depth visibility separate from whether the user can select a
point.</p>
</html>"));
end Inspection;
