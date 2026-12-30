// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model OpenHouse "Walk-through home in a rectified residential footprint"
  input Real streamed,hasStreet "A focused page owns proximity selection. Use mapped street access if supplied";
  input Real width,depth,eaves "Exterior dimensions and height to the eaves in metres";
  input Real centerE,centerN "Footprint centre in local survey metres";
  input Real approach,sideways "Street coordinates relative to facade centre, outward and along";
  input Real columns,entry "Bay count and door centre from the shared facade layout";
  output Real enabled,lift,height,thickness;
  output Real doorWidth,doorHeight,windowCenter,windowWidth,windowHeight,sill;
  model Recess "Inset every terrain triangle that can overlap the finished floor"
    input Real x,y,width,depth,cellSize,elevation,floorLevel;
    output Real level;
  protected
    Real margin;
  equation
    margin = sqrt(2)*cellSize;
    level = noEvent(if x >= -margin and x <= width+margin and y >= -margin and y <= depth+margin
      then min(elevation,floorLevel-0.12) else elevation);
  end Recess;

  model Approach "Hover just outside an opening facing its centre"
    input Real e,n,up,u,v,offset;
    output Real east,north,altitude,heading;
  equation
    east = e+u*offset+5*v;
    north = n+v*offset-5*u;
    altitude = up+1.30;
    heading = atan2(-v,u);
  end Approach;

  model Solid "Panels bounding the traversable floors in its local frame"
    input Real width,depth,height,wall,door,opening,lintel,window,glass,head,sill,index,roof;
    output Real count,x,y,z,w,d,h;
  protected
    Real a,b,c,f,left,right,top,bottom;
  equation
    count = 13;
    a = window-glass/2;
    b = window+glass/2;
    c = door-opening/2;
    f = door+opening/2;
    // Foundation and roof, sides, front jambs and heads, then rear exit.
    left = noEvent(if abs(index-4)<0.5 then width-wall elseif abs(index-6)<0.5 then b
      elseif abs(index-7)<0.5 or abs(index-12)<0.5 then f elseif abs(index-8)<0.5 or abs(index-10)<0.5 then a
      elseif abs(index-9)<0.5 or abs(index-13)<0.5 then c else 0);
    right = noEvent(if abs(index-3)<0.5 then wall elseif abs(index-5)<0.5 then a
      elseif abs(index-6)<0.5 or abs(index-11)<0.5 then c elseif abs(index-8)<0.5 or abs(index-10)<0.5 then b
      elseif abs(index-9)<0.5 or abs(index-13)<0.5 then f else width);
    bottom = noEvent(if abs(index-1)<0.5 then -0.45 elseif abs(index-2)<0.5 then height
      elseif abs(index-8)<0.5 then sill+head elseif abs(index-9)<0.5 or abs(index-13)<0.5 then lintel else 0);
    top = noEvent(if abs(index-1)<0.5 then 0 elseif abs(index-2)<0.5 then max(height+0.12,roof)
      elseif abs(index-10)<0.5 then sill else height);
    x = (left+right)/2;
    y = noEvent(if index<=4 then depth/2 elseif index<=10 then wall/2 else depth-wall/2);
    z = (bottom+top)/2;
    w = right-left;
    d = noEvent(if index<=4 then depth else wall);
    h = top-bottom;
  end Solid;

  model Furniture "Use the rendered partitions, carcasses, shelves and tabletops as solids"
    input Real width,depth,height;
    output Real solid;
  equation
    solid = noEvent(if height>=0.018 and max(width,depth)>=0.10 and min(width,depth)>=0.025
      then 1 else 0);
  end Furniture;

  model Tree "Stationary core of the trunk and stepped branch envelope independent of visual LOD"
    input Real radius,height,index;
    output Real count,z,halfWidth,halfHeight;
  equation
    count = 4;
    z = height*noEvent(if abs(index-1)<0.5 then 0.22 elseif abs(index-2)<0.5 then 0.49 elseif abs(index-3)<0.5 then 0.68 else 0.88);
    halfHeight = height*noEvent(if abs(index-1)<0.5 then 0.24 elseif abs(index-2)<0.5 then 0.11 else 0.10);
    halfWidth = radius*noEvent(if abs(index-1)<0.5 then 0.095 elseif abs(index-2)<0.5 then 0.50 elseif abs(index-3)<0.5 then 0.72 else 0.44);
  end Tree;

  model Crown "Keep measured trees outside open rooms and their approach corridors"
    input Real x,y,width,depth,door,doorWidth,windowCenter,windowWidth,radius;
    output Real available;
  protected
    Real across,along,wall,entrance,egress,view;
  equation
    across = max(0,max(-x,x-width));
    along = max(0,max(-y,y-depth));
    wall = sqrt(across^2+along^2);
    entrance = sqrt(max(0,abs(x-door)-doorWidth/2)^2+max(0,abs(y+3)-3)^2);
    egress = sqrt(max(0,abs(x-door)-doorWidth/2)^2+max(0,abs(y-depth-2)-2)^2);
    view = sqrt(max(0,abs(x-windowCenter)-windowWidth/2)^2+max(0,abs(y+2)-2)^2);
    available = max(0,min(radius,min(min(wall,entrance),min(egress,view))-0.40));
  end Crown;
  model Clearance "Remove trees that would need implausibly narrow crowns"
    input Real measured,available;
    output Real retainTree;
  equation
    retainTree = noEvent(if available>=min(measured,max(0.60,0.45*measured)) then 1 else 0);
  end Clearance;
protected
  Real pitch;
equation
  pitch = width/max(1,columns);
  thickness = 0.20;
  lift = 0.28;
  height = min(3.10,eaves-lift-0.12);
  doorWidth = min(2.10,0.62*pitch);
  doorHeight = min(2.40,height-0.15);
  windowCenter = entry-pitch;
  windowWidth = min(2.25,0.65*pitch);
  sill = 0.72;
  windowHeight = min(1.68,doorHeight-sill);
  // Keep the ground-floor entry window left of the aligned exits.
  enabled = noEvent(if (streamed>0 or centerE^2+centerN^2 <= 450^2) and width >= 6.4 and width <= 22
    and depth >= 7.2 and depth <= 24 and eaves <= 8.5 and height >= 2.58
    and ((streamed>0 and hasStreet<0.5) or (hasStreet>0 and approach >= 6.5 and approach <= 36 and abs(sideways) <= 0.65*approach))
    and windowCenter-0.5*windowWidth > thickness+0.10
    and entry+0.5*doorWidth < width-thickness-0.10 then 1 else 0);
  annotation(Documentation(info="<html><p>Dimensions are a procedural interpretation for aerial training. Footprint position, orientation and roof height are retained. Neither openings nor rooms are surveyed. Both door openings share one axis and the clear dimensions exclude the frame.</p></html>"));
end OpenHouse;
