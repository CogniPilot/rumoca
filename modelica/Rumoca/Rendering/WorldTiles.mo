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

  model SunShadow "Orthographic sun coverage and receiver offsets in the survey frame"
    input Real span "Ground coverage [m]";
    input Real size "Selected shadow map resolution, zero disables shadows";
    input Real sunUp "Vertical component of the unit light direction";
    output Real enabled,texel,recenter,nearPlane,farPlane,lightDistance;
    output Real normalTexels,normalBias,depthOffset,bias;
    output Real nearSplit,farSplit "Camera cascade boundaries [m]";
    output Real nearSpan,nearSize,nearDepthOffset "Local coverage, resolution and light-axis offset";
  equation
    enabled=noEvent(if span>0 and size>0 and sunUp>0 then 1 else 0);
    texel=max(0,span)/max(1,size);
    recenter=span/24;
    // The subject pass follows the vehicle. Restrict its depth as well as
    // its width so it does not redraw the ground far below an aircraft.
    lightDistance=noEvent(if span<=nearSpan then nearSpan else max(190,0.6*span));
    nearPlane=1;
    farPlane=noEvent(if span<=nearSpan then 2*lightDistance else 2*lightDistance+40);
    // Cover the filter footprint at grazing incidence. Keep the light-axis
    // offset small so wheels and skids meet their shadows.
    normalTexels=1.15+0.35*(1-min(1,max(0,sunUp)));
    normalBias=normalTexels*texel;
    depthOffset=min(0.04,0.2*texel);
    bias=-depthOffset/(farPlane-nearPlane);
    // A 350 m survey map at 2048 samples cannot resolve a 20 mm skid.
    // Use a second fit around the subject, retaining the scene-wide map.
    nearSplit=6;
    farSplit=128;
    nearSpan=2*nearSplit;
    nearSize=noEvent(if span>nearSpan then min(2048,max(0,size)) else 0);
    nearDepthOffset=0.2*nearSpan/max(1,size);
  end SunShadow;

  model ShadowSample "Bound the age of the district shadow in an aerial view"
    input Real eye,subject,terrain,farSplit "Elevations and far cascade range [m]";
    input Real seconds,previous "Simulation time and last district sample [s]";
    input Real sunChange "Distance between the current and sampled unit sun directions";
    input Real size "Width of the district shadow map in texels";
    output Real refresh;
  equation
    // A nearby receiver or a changed sun needs a current map. At altitude,
    // refresh distant actors at 8 Hz. The subject pass still runs every frame.
    refresh=noEvent(if min(eye,subject)<=terrain+farSplit or seconds<previous
      or seconds-previous>=0.125 or sunChange*size>=0.5 then 1 else 0);
  end ShadowSample;

  model Envelope "Conservative scenery extents for the renderer's frustum test"
    input Real minX,maxX,minZ,maxZ;
    input Real minY,maxY "Tile elevations in the scene datum. Older catalogs supply a zero-width range";
    output Real lowX,lowY,lowZ,highX,highY,highZ;
  equation
    lowX=minX-100;
    lowY=noEvent(if maxY>minY then minY-100 else -600);
    lowZ=minZ-100;
    highX=maxX+100;
    highY=noEvent(if maxY>minY then maxY+240 else 9200);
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

  model Launch "Static layers needed under a new subject before the first local step"
    input Real distance(unit="m") "Horizontal separation from the closed tile footprint";
    input Real initialGround,hasLayers,generated,hasRooms;
    input Real up(unit="m"),base(unit="m"),top(unit="m") "Spawn and terrain elevations in the same datum";
    output Real surface,rooms;
  equation
    // Include both sides of a seam, including roundoff in single-precision coordinates.
    // Generated building exteriors have no ground. The route ahead streams independently.
    surface=noEvent(if (initialGround>0 or hasLayers<=0) and generated<=0
      and distance<=0.01 then 1 else 0);
    rooms=noEvent(if surface>0 and hasRooms>0 and (top<=base or up<=top+12) then 1 else 0);
  end Launch;

  model Travel "Bounded tile prefetch along the subject's horizontal ground track"
    input Real x,z,seconds,priorX,priorZ,priorSeconds,leadX,leadZ;
    output Real aheadX,aheadZ;
  protected
    Real dt,dx,dz,run,scale,repeatSample;
  equation
    dt=seconds-priorSeconds;
    dx=x-priorX;
    dz=z-priorZ;
    run=sqrt(dx^2+dz^2);
    // Keep the prediction across redraws. A seek, reset or teleport starts a fresh track.
    repeatSample=noEvent(if dt<=0 and dt>=0 and run<=0 then 1 else 0);
    scale=noEvent(if dt>0 and dt<=1 and run<=450*dt then min(4/max(dt,1e-6),200/max(run,1e-6)) else 0);
    aheadX=x+scale*dx+repeatSample*leadX;
    aheadZ=z+scale*dz+repeatSample*leadZ;
  end Travel;

  model FlightTravel "Predict coarse scenery demand from the motion of the aircraft"
    input Real x,z,seconds,priorX,priorZ,priorSeconds,leadX,leadZ;
    output Real aheadX,aheadZ;
  protected
    Real dt,dx,dz,distance,speed,lead,hold;
  equation
    dt=seconds-priorSeconds;
    dx=x-priorX;
    dz=z-priorZ;
    distance=sqrt(dx^2+dz^2);
    speed=distance/max(1e-6,dt);
    hold=noEvent(if dt<=0 and dt>=0 and distance<=0 then 1 else 0);
    lead=noEvent(if dt>0 and dt<=2 and speed<=650 then
      min(4100,max(4*speed,16*speed-360))/max(distance,1e-6) else 0);
    aheadX=x+lead*dx+hold*leadX;
    aheadZ=z+lead*dz+hold*leadZ;
  end FlightTravel;

  model FlightDetail "Reduce high-resolution work when crossing a district at speed"
    input Real aboveGround,lookahead;
    output Real coarseOnly,roadRange,detailRadius,roadDetail,districtRange,roadJobs,districtJobs;
    output Real roadBytes,structureBytes,districtBytes "Resident geometry and texture budgets including LOD overlap";
  equation
    coarseOnly=noEvent(if aboveGround>420 or lookahead>1100 then 1 else 0);
    // Keep continuous streets under the larger building silhouettes. Fine
    // markings, sidewalks and actors follow low flight in a smaller ring.
    districtRange=2120;
    roadRange=2580;
    roadDetail=460;
    roadJobs=3;
    districtJobs=4;
    roadBytes=72*1024*1024;
    structureBytes=56*1024*1024;
    districtBytes=144*1024*1024;
    detailRadius=min(185,max(90,185-lookahead*.12));
  end FlightDetail;

  model Transition "Smooth the handoff only after replacement geometry is ready"
    input Real elapsed(unit="s");
    output Real mix,done;
  protected
    Real phase;
  equation
    phase=min(1,max(0,elapsed/1.2));
    mix=phase*phase*(3-2*phase);
    done=noEvent(if phase>=1 then 1 else 0);
  end Transition;

  model TileCoverage "Complementary half-open masks at the same sample on both surfaces"
    input Real pixelX,pixelY,low,high;
    output Real keepPixel;
  protected
    Real p,q,t;
  equation
    p=noEvent(floor(pixelX))*0.06711056+noEvent(floor(pixelY))*0.00583715;
    q=52.982*(p-noEvent(floor(p)));
    t=q-noEvent(floor(q));
    keepPixel=noEvent(if t>=low and t<high then 1 else 0);
  end TileCoverage;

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

  model Interior "Load rooms only near a detailed shell, with a wider exit distance"
    input Real eye(unit="m") "Horizontal camera distance from the tile footprint";
    input Real detailed,nearReady,active;
    output Real visible,priority;
  equation
    visible=noEvent(if detailed>0 and nearReady>0 and eye<=42+18*active then 1 else 0);
    priority=eye+75 "Load the closest street and shell tiles first";
  end Interior;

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
  annotation(Documentation(info="<html>
<p><code>Profile</code> uses negative detail and extent values to request the local defaults
of 198 and 630. Positions in the scene are ordered east, up and south, so increasing north
decreases the third coordinate.</p>
</html>"));
end WorldTiles;
