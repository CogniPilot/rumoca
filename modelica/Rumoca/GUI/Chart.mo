within Rumoca.GUI;
package Chart "North-up chart in local east/north metres, with logical pixels measured down from the top left"
  model MapScope "Fit live tracks when spawn markers are hidden, reverting to the survey if all tracks vanish"
    input Real showSpawns, spawnCount, trackCount, follow, base;
    output Real fitTracks, fitSurvey, tagCount;
  equation
    fitTracks = noEvent(if base>0 or follow>0 then 0 else 1);
    fitSurvey = noEvent(if showSpawns>0 or trackCount<=0 then fitTracks else 0);
    tagCount = noEvent(if showSpawns>0 then spawnCount else 0);
    annotation(Documentation(info="<html>
<p>With no fixed base or follow mode, the chart can fit live tracks. Showing spawn points or
losing the last track also selects the survey bounds. The tag count falls to zero when spawn
points are hidden.</p>
</html>"));
  end MapScope;

  model MapBounds "Include one surveyed or live point in the fitted area"
    input Real west,south,east,north,e,n;
    output Real left,bottom,right,top;
  equation
    left=min(west,e);
    bottom=min(south,n);
    right=max(east,e);
    top=max(north,n);
    annotation(Documentation(info="<html>
<p>Extend the existing bounds by one point in the same units. A point east of the current
rectangle increases the right edge. An interior point leaves all four edges unchanged.</p>
</html>"));
  end MapBounds;

  model MapFrame "A fixed anchor supersedes follow and survey fit until reset"
    input Real west,south,east,north,focusEast,focusNorth;
    input Real width,height,inset,span,follow,base,steps;
    output Real centerEast,centerNorth,scale;
  protected
    Real defaultScale,fitScale,fitted;
  equation
    defaultScale=noEvent(if span>0 then span/max(1,width) else 0.1);
    fitScale=max(defaultScale,max((east-west)/max(1,width-2*inset),(north-south)/max(1,height-2*inset)));
    fitted=noEvent(if base>0 then base else if follow>0 then defaultScale else fitScale);
    centerEast=noEvent(if base>0 or follow>0 then focusEast else (west+east)/2);
    centerNorth=noEvent(if base>0 or follow>0 then focusNorth else (south+north)/2);
    scale=fitted/(2.0^steps);
    annotation(Documentation(info="<html>
<p>The scale is metres per logical pixel. A positive base scale fixes the anchor at the focus.
Otherwise the model follows the focus or fits the rectangle. Increasing steps by one halves
the returned scale.</p>
</html>"));
  end MapFrame;

  model MapScreen "Local position to a point on the chart"
    input Real east,north,centerEast,centerNorth,width,height,scale;
    output Real x,y;
  equation
    x=(east-centerEast)/scale+width/2;
    y=(centerNorth-north)/scale+height/2;
  end MapScreen;

  model MapWorld "Inverse chart projection for plotting and gestures"
    input Real x,y,centerEast,centerNorth,width,height,scale;
    output Real east,north;
  equation
    east=centerEast+(x-width/2)*scale;
    north=centerNorth-(y-height/2)*scale;
  end MapWorld;

  model MapZoom "Discrete zoom stops relative to the initial scale"
    input Real prior,delta,limit;
    output Real steps;
  equation
    steps=min(limit,max(-limit,prior+delta));
  end MapZoom;

  model MapMotion "Keep the chart point under a drag or pinch stationary in the world"
    input Real prior,delta,limit,scale,width,height,centerEast,centerNorth,fromX,fromY,toX,toY;
    output Real steps,east,north,base;
  protected
    MapZoom zoom(prior=prior,delta=delta,limit=limit);
    MapWorld pin(x=fromX,y=fromY,centerEast=centerEast,centerNorth=centerNorth,
      width=width,height=height,scale=scale);
    MapWorld shift(x=toX,y=toY,centerEast=0,centerNorth=0,
      width=width,height=height,scale=base/(2.0^steps));
  equation
    steps=zoom.steps;
    base=scale*(2.0^prior);
    east=pin.east-shift.east;
    north=pin.north-shift.north;
  end MapMotion;

  model MapGesture "A tap tolerates five logical pixels, a wheel event moves one whole stop"
    input Real dx,dy,wheel;
    output Real dragged,step;
  equation
    dragged=noEvent(if dx*dx+dy*dy>25 then 1 else 0);
    step=noEvent(if wheel>0 then 1 else if wheel<0 then -1 else 0);
  end MapGesture;

  model MapPinch "Accumulate relative finger travel until a complete zoom stop is crossed"
    input Real ax,ay,bx,by,reference;
    output Real x,y,step,baseline;
  protected
    Real span,ratio,amount;
  equation
    x=(ax+bx)/2;
    y=(ay+by)/2;
    span=sqrt((bx-ax)^2+(by-ay)^2);
    ratio=noEvent(if reference>0 and span>0 then span/max(1e-15,reference) else 1);
    amount=1.5*log(ratio)/log(2.0);
    step=noEvent(if amount>=0 then floor(amount) else -floor(-amount));
    baseline=noEvent(if abs(step)>0 or reference<=0 then span else reference);
  end MapPinch;

  model MapLine "Leader segment direction, centered stroke and rectangular marker bounds"
    input Real x,y,u,v;
    output Real dx,dy,length,angle,left,top,width,height,midX,midY,rounded;
  equation
    dx=u-x;
    dy=v-y;
    length=sqrt(dx*dx+dy*dy);
    angle=noEvent(if length>0 then atan2(dy,dx) else 0);
    left=min(x,u);
    top=min(y,v);
    width=max(2,abs(dx));
    height=max(2,abs(dy));
    midX=(x+u)/2;
    midY=(y+v)/2;
    rounded=noEvent(floor(length+0.5));
  end MapLine;

  model MapFootprint "Envelope of the survey visible under a rotating viewport"
    input Real east,north,halfWidth,halfHeight,angle;
    output Real west,south,right,top;
  protected
    Real dx,dy,c,s;
  equation
    c=abs(cos(angle));
    s=abs(sin(angle));
    dx=c*halfWidth+s*halfHeight;
    dy=c*halfHeight+s*halfWidth;
    west=east-dx;
    south=north-dy;
    right=east+dx;
    top=north+dy;
  end MapFootprint;

  model MapSize "Visible dimensions in metres and corresponding screen scale"
    input Real width,height,scale;
    output Real halfWidth,halfHeight,pixels,extent,rounded;
  equation
    extent=width*scale;
    halfWidth=extent/2;
    halfHeight=height*scale/2;
    pixels=1/scale;
    rounded=noEvent(floor(extent+0.5));
  end MapSize;

  model MapRunway "Surveyed pavement and threshold points in local coordinates"
    input Real east,north,angle,length,breadth,nearInset,farInset,extension,pixels;
    output Real dx,dy,endEast,endNorth,nearEast,nearNorth,farEast,farNorth,width,reach;
  equation
    dx=cos(angle);
    dy=-sin(angle);
    endEast=east+length*dx;
    endNorth=north-length*dy;
    nearEast=east+nearInset*dx;
    nearNorth=north-nearInset*dy;
    farEast=east+(length-farInset)*dx;
    farNorth=north-(length-farInset)*dy;
    width=breadth*pixels;
    reach=extension*pixels;
  end MapRunway;

  model MapRunwayStrip "Runway stroke widths and text size in logical pixels. The moving map has its own symbol scale"
    input Real width,moving,compact;
    output Real pavement,border,strip,dash,gap,period,approach,halo,showCenter,centerWidth;
    output Real barRadius,barWidth,barBorder,nameSize,nameOutline;
  equation
    pavement=max(width,noEvent(if moving>0 then 5 else 3.5));
    border=pavement+noEvent(if moving>0 then 4 else 3);
    strip=noEvent(if moving>0 then 2 else pavement);
    dash=noEvent(if moving>0 then 9 else 5);
    gap=noEvent(if moving>0 then 9 else 4);
    period=dash+gap;
    approach=noEvent(if moving>0 then 2 else 1.5);
    halo=3;
    showCenter=noEvent(if width>5 then 1 else 0);
    centerWidth=1.5;
    barRadius=max(4,pavement/2);
    barWidth=2;
    barBorder=4;
    nameSize=noEvent(if moving>0 then 17 elseif compact>0 then 15 else 12);
    nameOutline=3.5;
  end MapRunwayStrip;

  model MapThreshold "Perpendicular threshold bar and outward approach to either end of the strip"
    input Real x,y,dx,dy,farEnd,barRadius,extension;
    output Real leftX,leftY,rightX,rightY,endX,endY;
  protected
    Real distance;
  equation
    leftX=x+dy*barRadius;
    leftY=y-dx*barRadius;
    rightX=x-dy*barRadius;
    rightY=y+dx*barRadius;
    distance=noEvent(if farEnd>0 then extension else -extension);
    endX=x+dx*distance;
    endY=y+dy*distance;
  end MapThreshold;

  model MapRunwayName "Search beside the strip before trying a second row. Cockpit names continue along the axis"
    input Real ax,ay,bx,by,dx,dy,farEnd,width,height,stripWidth,size,moving,index;
    output Real u,v,inside,more,radius,spaceX,spaceY;
  protected
    Real gap,side,x,y,outward,span;
  equation
    gap=max(14,stripWidth/2+size*.8);
    side=noEvent(if index<1 then 1 elseif index<2 then -1 elseif index<3 then 2 else -2);
    x=noEvent(if farEnd>0 then bx else ax);
    y=noEvent(if farEnd>0 then by else ay);
    outward=noEvent(if farEnd>0 then 22 else -22);
    u=noEvent(if moving>0 then x+outward*dx else x-side*gap*dy);
    v=noEvent(if moving>0 then y+outward*dy else y+side*gap*dx);
    span=sqrt((ax-bx)^2+(ay-by)^2);
    inside=noEvent(if moving>0 then (if u>=18 and u<width-18 and v>=24 and v<height-24 then 1 else 0)
      elseif span>=size*1.8 and u>=size and v>=size*.7 and u<=width-size and v<=height-size*.7 then 1 else 0);
    more=noEvent(if moving<=0 and index<3 and span>=size*1.8 then 1 else 0);
    radius=size*.6;
    spaceX=noEvent(if moving>0 then 32 else size*1.6);
    spaceY=noEvent(if moving>0 then 38 else size*1.3);
  end MapRunwayName;

  model MapMovingRunway "Pavement, dash and two end names for the heading-up display stroke buffer"
    input Real ax,ay,bx,by,dx,dy,width,height,stripWidth;
    output Real border,pavement,strip,period,dash,approach,nameSize,spaceX,spaceY;
    output Real nearX,nearY,showNear,farX,farY,showFar;
  protected
    MapRunwayStrip ink(width=stripWidth,moving=1,compact=0);
    MapRunwayName first(ax=ax,ay=ay,bx=bx,by=by,dx=dx,dy=dy,farEnd=0,width=width,height=height,
      stripWidth=stripWidth,size=ink.nameSize,moving=1,index=0);
    MapRunwayName last(ax=ax,ay=ay,bx=bx,by=by,dx=dx,dy=dy,farEnd=1,width=width,height=height,
      stripWidth=stripWidth,size=ink.nameSize,moving=1,index=0);
  equation
    border=ink.border;
    pavement=ink.pavement;
    strip=ink.strip;
    period=ink.period;
    dash=ink.dash;
    approach=ink.approach;
    nameSize=ink.nameSize;
    spaceX=first.spaceX;
    spaceY=first.spaceY;
    nearX=first.u;
    nearY=first.v;
    showNear=first.inside;
    farX=last.u;
    farY=last.v;
    showFar=last.inside;
  end MapMovingRunway;

  model OverlayDensity "Backing pixels for a small chart or a full-screen physics overlay"
    input Real width,height,density,inspection;
    output Real ratio,columns,rows;
  equation
    ratio=min(noEvent(if inspection>0 then 2 else 3),density);
    columns=noEvent(floor(width*ratio+.5));
    rows=noEvent(floor(height*ratio+.5));
  end OverlayDensity;

  model MapRotated "Point and unit direction on the heading-up flight display"
    input Real east,north,centerEast,centerNorth,width,height,radius,heading,ux,uy;
    output Real x,y,dx,dy,pixels;
  protected
    Real c,s,left,down;
  equation
    pixels=width*.5/radius;
    left=(east-centerEast)*pixels;
    down=(centerNorth-north)*pixels;
    c=cos(heading);
    s=sin(heading);
    x=width*.5+c*left+s*down;
    y=height*.5+c*down-s*left;
    dx=c*ux+s*uy;
    dy=c*uy-s*ux;
  end MapRotated;

  model MapDash "An individual approach dash for a stroke buffer without dashed lines"
    input Real x,y,dx,dy,farEnd,offset,dash;
    output Real ax,ay,bx,by;
  protected
    Real direction;
  equation
    direction=noEvent(if farEnd>0 then 1 else -1);
    ax=x+dx*direction*offset;
    ay=y+dy*direction*offset;
    bx=x+dx*direction*(offset+dash);
    by=y+dy*direction*(offset+dash);
  end MapDash;

  model MapClearance "Keep labels off the finite runway, including its ends"
    input Real x,y,ax,ay,bx,by,dx,dy,width,radius;
    output Real clear;
  protected
    Real d,gap;
  equation
    d=min(sqrt((bx-ax)^2+(by-ay)^2),max(0,(x-ax)*dx+(y-ay)*dy));
    gap=radius+width/2;
    clear=noEvent(if (x-ax-d*dx)^2+(y-ay-d*dy)^2>gap*gap then 1 else 0);
  end MapClearance;

  model MapTag "Search three rings around a fixed spawn point, cardinal directions before diagonals"
    input Real x,y,width,height,marker,index;
    output Real u,v,inside,more,nearTag,nearPoint,radius;
  protected
    Real gap,ring,direction,offsetX,offsetY;
  equation
    gap=marker+2;
    ring=noEvent(floor(index/8));
    direction=index-8*ring;
    offsetX=noEvent(if direction<1 or (direction>=3 and direction<4) then 0
      else if direction<2 or (direction>=4 and direction<5) or (direction>=6 and direction<7) then 1 else -1);
    offsetY=noEvent(if direction>=1 and direction<3 then 0
      else if direction<1 or (direction>=4 and direction<6) then -1 else 1);
    u=x+gap*(ring+1)*offsetX;
    v=y+gap*(ring+1)*offsetY;
    inside=noEvent(if min(min(u,v),min(width-u,height-v))>=gap/2 then 1 else 0);
    more=noEvent(if index<23 then 1 else 0);
    nearTag=gap-0.1;
    nearPoint=0.65*gap;
    radius=0.55*gap;
  end MapTag;

  model MapCircle "Clearance from a point symbol or numbered tag"
    input Real u,v,a,b,radius;
    output Real clear;
  equation
    clear=noEvent(if (u-a)^2+(v-b)^2>=radius*radius then 1 else 0);
  end MapCircle;

  model MapName "Keep a landmark caption inside the chart and near its surveyed point"
    input Real x,y,width,height,marker,letters,index;
    output Real u,v,inside,more,half,dx,dy;
  protected
    Real pair,side;
  equation
    half=5+4*letters;
    pair=noEvent(floor(index/2));
    side=noEvent(if index>2*pair then -pair-1 else pair+1);
    dy=marker+2;
    dx=half+dy/2;
    u=max(half,min(x,width-half));
    v=y+dy*side;
    inside=noEvent(if min(min(x,y),min(width-x,height-y))>=0 and v>=9 and v<=height-9 then 1 else 0);
    more=noEvent(if index<5 and min(min(x,y),min(width-x,height-y))>=0 then 1 else 0);
  end MapName;

  model MapBox "Test point against a label exclusion rectangle"
    input Real u,v,a,b,dx,dy,inclusive;
    output Real overlap;
  protected
    Real gap;
  equation
    gap=max(abs(u-a)-dx,abs(v-b)-dy);
    overlap=noEvent(if gap<0 or (inclusive>0 and gap<=0) then 1 else 0);
  end MapBox;

  model MapTrack "Try the nearest horizontal columns first, alternating above and below the track"
    input Real x,y,width,height,symbolSize,labelWidth,labelHeight,index,count,best;
    output Real u,v,visible,valid,lead,markerX,markerY,labelX,labelY;
  protected
    Real slot,column,ring,dx,dy,stride,offset,distance;
  equation
    slot=noEvent(floor(index/7));
    column=index-7*slot;
    ring=noEvent(floor((slot+1)/2));
    dx=(labelWidth+symbolSize)/2+3;
    dy=(labelHeight+symbolSize)/2+3;
    stride=labelWidth+3;
    offset=noEvent(if column<1 then 0 else if column<2 then -dx else if column<3 then dx
      else if column<4 then -stride else if column<5 then stride else if column<6 then -2*stride else 2*stride);
    distance=ring*(labelHeight+3);
    u=max(labelWidth/2+1,min(x+offset,width-labelWidth/2-1));
    v=max(labelHeight/2+1,min(y+noEvent(if slot<2*ring then -distance else distance),height-labelHeight/2-1));
    lead=sqrt((x-u)^2+(y-v)^2);
    markerX=dx-1;
    markerY=dy-1;
    labelX=labelWidth+2;
    labelY=labelHeight+2;
    visible=noEvent(if min(min(x,y),min(width-x,height-y))>=0 then 1 else 0);
    // Compare the bound before starting a ring. Clipping at the edge can
    // shorten either leader, so always inspect both sides of a started ring.
    valid=noEvent(if ring>count or (column<1 and slot<2*ring and distance>best) then 0 else 1);
  end MapTrack;

  model MapScore "Retain the first candidate on ties, penalizing covered symbols and names"
    input Real width,height,lead,marker,label,best;
    output Real cost,selectSite;
  equation
    cost=lead+marker*height+label*(width+height);
    selectSite=noEvent(if cost<best then 1 else 0);
    annotation(Documentation(info="<html><p>Each visible aircraft keeps its surveyed position.
    Only the callsign moves. Try the sites in <code>MapTrack</code> order, charging one chart
    height for obscuring a symbol and one width plus one height for covering an earlier name.
    A strictly smaller cost replaces the current site so tied positions stay stable.</p></html>"));
  end MapScore;
  annotation(Documentation(info="<html>
<p>Map east and north in metres to a north-up display whose pixel origin is at the upper left.
<a href=\"modelica://Rumoca.GUI.Chart.MapBounds\">MapBounds</a> expands the data rectangle and
<a href=\"modelica://Rumoca.GUI.Chart.MapFrame\">MapFrame</a> selects the centre and
scale.</p>
</html>"));
end Chart;
