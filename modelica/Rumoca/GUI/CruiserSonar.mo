// SPDX-License-Identifier: Apache-2.0
within Rumoca.GUI;
package CruiserSonar "Surface cruiser imaging display and the registered depth chart"
  record Panel "Canvas and readout labels for the cruiser instruments"
    parameter String bottom="Seabed", structure="Structure", fish="Fish", animal="Large animal";
    parameter String ahead="ahead", port="port", starboard="starboard";
    parameter String empty="No returns", waiting="Acquiring sonar…", offline="Sonar unavailable";
    parameter String depth="Depth below transducer", slant="Slant range", units="Depths in m";
    parameter String water="#91bdcd", deep="#a9d1d8", shoal="#c0dfe1", shallow="#daebe5", land="#eddfb5";
    parameter String background="#08171b", bottomInk="#64b9a6", structureInk="#edc477";
    parameter String fishInk="#f7e3a1", animalInk="#ff9d5d", selectedInk="#fff5d6";
  end Panel;

  model SonarSetup "Forward fan in the cruiser body frame, metres and radians"
    output Real bearings, elevations, halfBearing, mountX, mountY, mountZ;
    output Real nearRange, middleRange, farRange, periodMs, guideSteps;
    output Real guide1, guide2, guide3, guideCount, fullCircle, selectionRadius;
    output Real seabed, structure, fish, animal, deep, shoal, shallow;
  equation
    bearings = 21;
    elevations = 11;
    halfBearing = atan2(1,1);
    mountX = 1;
    mountY = 0;
    mountZ = -.81;
    nearRange = 100;
    middleRange = 200;
    farRange = 350;
    periodMs = 400;
    guideSteps = 12;
    guide1 = 6;
    guide2 = 12;
    guide3 = 18;
    guideCount = 2*guideSteps+1;
    fullCircle = 2*atan2(0,-1);
    selectionRadius = 6;
    seabed = 1;
    structure = 2;
    fish = 3;
    animal = 4;
    deep = -10;
    shoal = -6;
    shallow = -3;
  end SonarSetup;

  model SonarReturn "Convert slant range and elevation into forward, port, up"
    input Real rangeM, bearing, elevation;
    output Real ahead, port, up, degrees, side, below;
  equation
    ahead = rangeM*cos(elevation)*cos(bearing);
    port = rangeM*cos(elevation)*sin(bearing);
    up = rangeM*sin(elevation);
    degrees = abs(bearing)*180/atan2(0,-1);
    side = noEvent(if degrees<.1 then 0 elseif bearing>0 then 1 else -1);
    below = -up;
  end SonarReturn;

  model SonarSelect "Prefer biological echoes, then the nearest return within that class"
    input Real rangeM, kind, nearest, hasAnimal;
    output Real take, animal;
  equation
    animal = noEvent(if kind>=3 then 1 else 0);
    take = noEvent(if animal>hasAnimal or (animal>=hasAnimal and rangeM<nearest) then 1 else 0);
  end SonarSelect;

  model SonarEdge "Resolve grazing bottom beams separately from isolated structures and schools"
    input Real ax,ay,az,bx,by,bz,rangeA,rangeB,kind;
    output Real joined, nearby;
  protected
    Real h2, gap, distance, nearest, bottom, hull, echo, school;
  equation
    h2 = (ax-bx)^2+(ay-by)^2;
    gap = abs(az-bz);
    distance = sqrt(h2+gap^2);
    nearest = min(rangeA,rangeB);
    bottom = gap-(1.1+.26*sqrt(h2));
    hull = distance-max(.8,nearest*.23);
    echo = abs(rangeA-rangeB)-max(.65,.15*nearest);
    school = distance-1.5;
    joined = noEvent(if (kind<1.5 and bottom<=0) or (kind>=1.5 and hull<=0) then 1 else 0);
    nearby = noEvent(if (kind<2.5 and echo<=0) or (kind>=2.5 and school<=0) then 1 else 0);
  end SonarEdge;

  model SonarNeighbors "Adjacent returns with no wrap across the fan"
    input Real beam;
    output Real left, right, above, below;
  protected
    SonarSetup fan;
    Real column;
  equation
    column = beam-noEvent(floor(beam/fan.bearings))*fan.bearings;
    left = noEvent(if column>0 then beam-1 else -1);
    right = noEvent(if column<fan.bearings-1 then beam+1 else -1);
    above = beam-fan.bearings;
    below = beam+fan.bearings;
  end SonarNeighbors;

  model SonarCluster "Reject sparse and physically small groups"
    input Real count, kind, lowX, lowY, lowZ, highX, highY, highZ;
    output Real contact;
  protected
    Real span;
  equation
    span = max(highX-lowX,max(highY-lowY,highZ-lowZ));
    contact = noEvent(if count>=3 and (span>=.8 or (kind<2.5 and count>=9)) then 1 else 0);
  end SonarCluster;

  model SonarAlarm
    input Real rangeM;
    output Real intervalMs;
  equation
    intervalMs = 900+85*rangeM;
  end SonarAlarm;

  model SonarScreen "Perspective looking down from astern. Positive port is to the left"
    input Real ahead, port, up, rangeM, kind;
    output Real x, y, depth, radius, left, top, right, bottom;
  protected
    Real tilt, forward, across, scale;
  equation
    tilt = 34*atan2(0,-1)/180;
    forward = ahead*(36/rangeM);
    across = port*(36/rangeM);
    depth = 46+cos(tilt)*forward-sin(tilt)*up;
    scale = 510/depth;
    x = 320-scale*across;
    y = 173-scale*(sin(tilt)*forward+cos(tilt)*up-7.3);
    radius = noEvent(if kind>3.5 then 5 elseif kind>=2 then 3.4 else 1.8);
    left = x-radius;
    top = y-radius;
    right = x+radius;
    bottom = y+radius;
  end SonarScreen;

  model SonarRing "Outer fan guides are iso-slant lines, including below the transducer"
    input Real rangeM, ring, index, below;
    output Real metres, x, y, labelX, labelY;
  protected
    SonarSetup fan;
    Real radius, bearing;
    SonarScreen point(ahead=radius*cos(bearing),port=radius*sin(bearing),up=-below,rangeM=rangeM,kind=0);
  equation
    metres = noEvent(if below>0 then rangeM elseif rangeM>=fan.farRange then
      min(rangeM,ring*fan.nearRange) else ring*rangeM/4);
    radius = sqrt(max(0,metres^2-below^2));
    bearing = fan.halfBearing*(index/fan.guideSteps-1);
    x = point.x;
    y = point.y;
    labelX = x+noEvent(if below>0 then -7 else 7);
    labelY = y+noEvent(if below>0 then 5 else 2);
  end SonarRing;

  model SonarFace "Two-sided diffuse shading and painter depth of a measured triangle"
    input Real ax,ay,az,bx,by,bz,cx,cy,cz,depthA,depthB,depthC,kind;
    output Real red,green,blue,depth;
  protected
    Real nx,ny,nz,normal,light,fade;
  equation
    nx = (by-ay)*(cz-az)-(bz-az)*(cy-ay);
    ny = (bz-az)*(cx-ax)-(bx-ax)*(cz-az);
    nz = (bx-ax)*(cy-ay)-(by-ay)*(cx-ax);
    normal = sqrt(nx^2+ny^2+nz^2);
    light = .77+noEvent(if nz<0 then -.22 else .22)*(.23*nx+.46*ny+.86*nz)/
      noEvent(if normal>0 then normal else 1);
    fade = min(1,-(az+bz+cz)/54);
    red = noEvent(floor(.5+light*(if kind<1.5 then 90-24*fade else 229-42*fade)));
    green = noEvent(floor(.5+light*(if kind<1.5 then 172-29*fade else 176-40*fade)));
    blue = noEvent(floor(.5+light*(if kind<1.5 then 150-12*fade else 105-20*fade)));
    depth = (depthA+depthB+depthC)/3;
  end SonarFace;

  model SonarHit "CSS pixels, independent of the drawing buffer resolution"
    input Real x,y,width,height,left,top,displayWidth,displayHeight,pointerX,pointerY;
    output Real score;
  protected
    Real d2;
  equation
    d2 = (pointerX-left-x*displayWidth/width)^2+(pointerY-top-y*displayHeight/height)^2;
    score = noEvent(if d2<15^2 then d2 else -1);
  end SonarHit;

  model SonarChart "North-up chart extent, grid anchor and own-ship direction"
    input Real east,north,yaw,rangeM,width,height,fit;
    output Real centerEast,centerNorth,scale,grid,startE,startN,bar,heading;
    output Real startAngle,endAngle,reach,leadX,leadY;
    output Real northX,northY,tipX,tipY,tailLeft,tailRight,tailY,barEnd,unitsX,unitsY;
    output Real bowY,beam,sternY,notchY,echoSize,echoHalf;
  protected
    Real offset;
    SonarSetup fan;
  equation
    offset = noEvent(if fit>0 then .38*rangeM else 0);
    scale = noEvent(if fit>0 then max(200,2.35*rangeM) else 200)/width;
    centerEast = east+offset*cos(yaw);
    centerNorth = north+offset*sin(yaw);
    grid = noEvent(if fit>0 and rangeM>=fan.middleRange then 100 else 25);
    startE = -noEvent(floor(-(centerEast-width*scale/2)/grid))*grid;
    startN = noEvent(floor((centerNorth+height*scale/2)/grid))*grid;
    bar = grid/scale;
    heading = -yaw+atan2(1,0);
    startAngle = -yaw-fan.halfBearing;
    endAngle = -yaw+fan.halfBearing;
    reach = rangeM/scale;
    leadX = cos(yaw)*reach;
    leadY = -sin(yaw)*reach;
    northX = width-32;
    northY = 28;
    tipX = width-26;
    tipY = 35;
    tailLeft = tipX-5;
    tailRight = tipX+5;
    tailY = 50;
    barEnd = 16+bar;
    unitsX = width-16;
    unitsY = height-17;
    bowY = -10;
    beam = 6;
    sternY = 7;
    notchY = 4;
    echoSize = 2.8;
    echoHalf = echoSize/2;
  end SonarChart;

  model SonarFix "Mount and measured point from transducer FLU to local east and north"
    input Real east,north,roll,pitch,yaw,ahead,port,up;
    output Real fixEast,fixNorth;
  protected
    SonarSetup fan;
    Real x,y,z;
  equation
    y = cos(roll)*(port+fan.mountY)-sin(roll)*(up+fan.mountZ);
    z = sin(roll)*(port+fan.mountY)+cos(roll)*(up+fan.mountZ);
    x = cos(pitch)*(ahead+fan.mountX)+sin(pitch)*z;
    fixEast = east+cos(yaw)*x-sin(yaw)*y;
    fixNorth = north+sin(yaw)*x+cos(yaw)*y;
  end SonarFix;

  model SonarCrossing "Interpolate a level on a measured terrain triangle edge"
    input Real a,b,valueA,valueB,level,columns,rows,width,height,cx,cy;
    output Real east,north;
  protected
    Real stride,t,rowA,rowB,colA,colB;
  equation
    stride = columns+1;
    rowA = noEvent(floor(a/stride));
    rowB = noEvent(floor(b/stride));
    colA = a-rowA*stride;
    colB = b-rowB*stride;
    t = (level-valueA)/(valueB-valueA);
    east = cx+width*((colA+t*(colB-colA))/columns-.5);
    north = cy+height*((rowA+t*(rowB-rowA))/rows-.5);
  end SonarCrossing;

  model SonarContour "Fallback ray for a continuous height service without survey triangles"
    input Real index,survey,width,height,lo,hi,cx,cy;
    output Real count,limit,iterations,mid,sampleX,sampleY,east,north;
  protected
    Real angle,x,y;
  equation
    count = noEvent(if survey>0 then 288 else 96);
    iterations = 14;
    angle = 2*atan2(0,-1)*index/count;
    x = 17*cos(angle);
    y = 11*sin(angle);
    limit = noEvent(if survey>0 then min(width/max(abs(x),1e-12),height/max(abs(y),1e-12))/2 else 3);
    mid = (lo+hi)/2;
    sampleX = mid*x;
    sampleY = mid*y;
    east = cx+lo*x;
    north = cy+lo*y;
  end SonarContour;

  model SonarBand "Place depth text only when the local chart has room"
    input Real level,scale,count;
    output Real label,metres;
  equation
    label = noEvent(if level<0 and scale<1 then
      floor(count*(if level> -4 then 60 elseif level> -8 then 71 else 82)/96) else -1);
    metres = -level;
  end SonarBand;

  model SonarWreck "Axis-aligned bounds in chart pixels"
    input Real x,y,halfLength,halfBeam,scale;
    output Real left,top,width,height,textY;
  equation
    width = 2*halfLength/scale;
    height = 2*halfBeam/scale;
    left = x-width/2;
    top = y-height/2;
    textY = y+height/2+16;
  end SonarWreck;
  annotation(Documentation(info="<html>
<p>The fan display uses slant range and angles in the vessel frame. The chart uses local east
and north positions. A forward-looking display and a north-up chart therefore show different
orientations of the same return.</p>
</html>"));
end CruiserSonar;
