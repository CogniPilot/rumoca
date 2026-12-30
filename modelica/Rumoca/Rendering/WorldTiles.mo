// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package WorldTiles "Catalog placement and scenery residency in the east/up/south scene frame"
  model Profile "District metadata overrides the local driving defaults"
    input Real detail,extent,altitude,ceiling;
    output Real nearRange,farRange,high,anisotropy;
  equation
    nearRange=noEvent(if detail<0 then 198 else detail);
    farRange=noEvent(if extent<0 then 630 else extent);
    high=noEvent(if altitude>ceiling then 1 else 0);
    anisotropy=4;
  end Profile;

  model Envelope "Conservative scenery extents for the renderer's frustum test"
    input Real minX,maxX,minZ,maxZ;
    output Real lowX,lowY,lowZ,highX,highY,highZ;
  equation
    lowX=minX-100;
    lowY=-100;
    lowZ=minZ-100;
    highX=maxX+100;
    highY=240;
    highZ=maxZ+100;
  end Envelope;

  model Footprint "Shortest horizontal distance to the tile and box query broad phase"
    input Real minX,maxX,minZ,maxZ,x,z;
    output Real distance,nearby;
  protected
    Real dx,dz;
  equation
    dx=max(0,max(minX-x,x-maxX));
    dz=max(0,max(minZ-z,z-maxZ));
    distance=sqrt(dx^2+dz^2);
    nearby=noEvent(if max(dx,dz)<=120 then 1 else 0);
  end Footprint;

  model Choice "Visibility and detail hysteresis followed by subject, eye and travel priority"
    input Real focus,eye,route,nearRange,farRange,active,wasNear,resident,high;
    output Real visible,detailed,priority;
  protected
    Real reach,ahead;
  equation
    reach=farRange+95*active;
    visible=noEvent(if min(min(focus,eye),route)<=reach then 1 else 0);
    detailed=noEvent(if high<=0 and min(focus,min(eye+45,route+55))<=nearRange+67*wasNear then 1 else 0);
    ahead=route+noEvent(if min(focus,eye)<=reach then 125 else 725);
    priority=min(focus,min(eye+25,ahead))+30*resident;
  end Choice;

  model Queue "Available requests and retry deadline in update ticks"
    input Real frame,busy,concurrency;
    output Real slots,retryAt;
  equation
    slots=max(0,noEvent(if concurrency<0 then 4 else concurrency)-busy);
    retryAt=frame+20;
  end Queue;

  model Obstacle "Distance to the circumscribed footprint of a scenery collision box"
    input Real east,north,boxEast,boxNorth,halfEast,halfNorth;
    output Real distance,includeBox;
  equation
    distance=sqrt((east-boxEast)^2+(north-boxNorth)^2)-sqrt(halfEast^2+halfNorth^2);
    includeBox=noEvent(if distance<24 then 1 else 0);
  end Obstacle;

  constant Real shorePitch(unit="m")=128 "Cell size of the local ENU shoreline index";

  model ShoreBounds "Inclusive cell bounds of a mapped water triangle"
    input Real ax,ay,bx,by,cx,cy;
    output Real firstI,lastI,firstJ,lastJ;
  equation
    firstI=noEvent(floor(min(ax,min(bx,cx))/shorePitch));
    lastI=noEvent(floor(max(ax,max(bx,cx))/shorePitch));
    firstJ=noEvent(floor(min(ay,min(by,cy))/shorePitch));
    lastJ=noEvent(floor(max(ay,max(by,cy))/shorePitch));
  end ShoreBounds;

  model ShoreCell "Cell of a body or wheel contact in local ENU meters"
    input Real east,north;
    output Real i,j;
  equation
    i=noEvent(floor(east/shorePitch));
    j=noEvent(floor(north/shorePitch));
  end ShoreCell;

  model ShoreContact "Closed triangle test for either winding, preserving openings under bridges"
    input Real ax,ay,bx,by,cx,cy,east,north;
    output Real wet;
  protected
    Real ab,bc,ca;
  equation
    ab=(bx-ax)*(north-ay)-(by-ay)*(east-ax);
    bc=(cx-bx)*(north-by)-(cy-by)*(east-bx);
    ca=(ax-cx)*(north-cy)-(ay-cy)*(east-cx);
    wet=noEvent(if (ab>=0 and bc>=0 and ca>=0) or (ab<=0 and bc<=0 and ca<=0) then 1 else 0);
  end ShoreContact;

  model Spawn "Use the floating model's lift at or below the water datum"
    input Real water,waterHeight,up,surfaceOffset,lift,groundLift,heading,hasHeading;
    output Real height,yaw,compass;
  equation
    height=up+surfaceOffset+noEvent(if water>0 and up<=waterHeight then lift else groundLift);
    compass=noEvent(if hasHeading>0 then heading else atan2(1,0));
    yaw=atan2(1,0)-compass;
  end Spawn;

  model Surface "Ground extent, water plane and daylight backdrop"
    input Real water;
    output Real size,segments,rotation,red,green,blue,fogStart,fogEnd;
  equation
    size=noEvent(if water>0 then 6000 else 1800);
    segments=192;
    rotation=-atan2(1,0);
    red=158;
    green=196;
    blue=222;
    fogStart=500;
    fogEnd=4500;
  end Surface;
  model Preview "Empty grid, camera, sky and illumination before a catalog world takes over"
    input Real deviceRatio;
    output Real spacing,minSpacing,maxSpacing,stepSpacing,ratio;
    output Real background,fogStart,fogEnd,sunX,sunY,sunZ,sky,ground,intensity;
    output Real fov,nearPlane,farPlane;
  equation
    spacing=1;
    minSpacing=1;
    maxSpacing=8;
    stepSpacing=1;
    ratio=min(deviceRatio,2);
    background=102*65536+125*256+132;
    fogStart=35;
    fogEnd=260;
    sunX=.4;
    sunY=-.3;
    sunZ=.8;
    sky=240*65536+244*256+255;
    ground=116*65536+113*256+96;
    intensity=2.1;
    fov=48;
    nearPlane=.05;
    farPlane=700;
  end Preview;

  model ActorTick "Consume one fixed step of the capped standalone scene clock"
    input Real pending,deltaMs,clock;
    output Real step,advance,remainder,nextTime;
  protected
    Real elapsed;
  equation
    step=.02;
    elapsed=min(.15,pending+deltaMs/1000);
    advance=noEvent(if elapsed>=step then 1 else 0);
    remainder=elapsed-advance*step;
    nextTime=clock+advance*step;
  end ActorTick;

  model Viewport "Physical buffer dimensions and lens shift for a docked scene view"
    input Real width,height,ratio,left,bottom,hasInset,onBoard;
    output Real columns,rows,aspect,shift,x,y;
  equation
    columns=noEvent(floor(width*ratio));
    rows=noEvent(floor(height*ratio));
    aspect=width/max(1,height);
    shift=noEvent(if hasInset>0 and onBoard<=0 then 1 else 0);
    x=-left/2;
    y=bottom/2;
  end Viewport;
end WorldTiles;
