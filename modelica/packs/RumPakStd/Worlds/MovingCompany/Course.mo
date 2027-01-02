// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
package Course "Individual lanes of the stair and carton curriculum"
  model Catalog
    constant Integer count=4096;
    constant Integer flights[8]={5,12,7,10,6,11,8,9};
    constant Integer routes[16]={0,4,1,-2,0,-3,2,-1,0,3,-1,2,0,-4,-2,1};
    constant String names[5]={"Straight","Quarter turn","Switchback","Offset","Three turns"};
    constant String direction[3]={""," right"," left"};
    constant String boxes[6,3]={{"Standard","M","#27619b"},{"Compact","XS","#af4829"},
      {"Small","S","#297356"},{"Medium","M","#3150a5"},{"Large","L","#924426"},
      {"Extra large","XL","#38416d"}};
  end Catalog;

  model Draw "One step of the 32-bit congruential sequence. Products fit exactly in a Real"
    input Real seed;
    output Real state, fraction;
  protected
    constant Real period=4294967296;
    Real raw;
  equation
    raw=1664525*seed+1013904223;
    state=raw-period*noEvent(floor(raw/period));
    fraction=state/period;
  end Draw;

  model Lane "Adjacent pairs alternate flight height and handedness independently of carton size"
    input Real id, columns, boxCount, flightCount, routeCount;
    input Real halfRun, halfRise, halfWidth, halfDepth, halfSpan, baseMass;
    output Real flightIndex, routeIndex, finish, run, rise, width, depth, span, kind, mass;
  protected
    Real col, row, x, y, flight, route, paint, carton, limit;
    Draw a(seed=id), b(seed=a.state), c(seed=b.state), d(seed=c.state), e(seed=d.state), f(seed=e.state);
  equation
    row=noEvent(floor(id/columns));
    col=id-columns*row;
    x=noEvent(floor(col/2));
    y=noEvent(floor(row/2));
    flight=x+3*y;
    route=x+5*y;
    flightIndex=flight-flightCount*noEvent(floor(flight/flightCount));
    routeIndex=route-routeCount*noEvent(floor(route/routeCount));
    paint=col+3*row+x+y;
    finish=paint-8*noEvent(floor(paint/8));
    carton=x+2*y+(col-2*x)+3*(row-2*y);
    kind=carton-boxCount*noEvent(floor(carton/boxCount));
    limit=noEvent(if kind>=4 then 9 else 19);
    run=noEvent(if id<1 then 2*halfRun else (30+floor(8*a.fraction))/100);
    rise=noEvent(if id<1 then 2*halfRise else (11+floor(8*b.fraction))/100);
    width=noEvent(if id<1 then 2*halfWidth else (12+floor(7*c.fraction))/10);
    depth=noEvent(if id<1 then 2*halfDepth else (19+floor(8*d.fraction))/10);
    span=noEvent(if id<1 then 2*halfSpan else (20+floor(8*e.fraction))/10);
    mass=noEvent(if id<1 then baseMass else (2+floor(limit*f.fraction))/2);
  end Lane;

  model FlightPlan "Lane zero uses the actual imported stair flight"
    input Real id, baseCount, flight, route, destinationE;
    output Real n, turns, count, label, hand;
    output Real east, north, dx, dy, corner, level, pad, westBound, southBound, eastBound, northBound;
  equation
    n=noEvent(if id<1 then baseCount else flight);
    label=abs(route);
    hand=noEvent(if route<0 then 1 elseif route>0 then 2 else 0);
    turns=noEvent(if label>3 then 3 else min(2,label));
    count=n+turns+1;
    east=0;
    north=0;
    dx=1;
    dy=0;
    corner=0;
    level=0;
    pad=0;
    westBound=destinationE-.38;
    southBound=-1.25;
    eastBound=0;
    northBound=.42;
  end FlightPlan;

  model Block "One row in Layout.blocks order, including the terminal landing and heading"
    input Real n, turns, route, run, rise, width, depth, span;
    input Real east, north, dx, dy, corner, level, pad;
    input Real westBound, southBound, eastBound, northBound;
    output Real x, y, top, halfX, halfY, halfZ, yaw, isPad;
    output Real nextX, nextY, nextDx, nextDy, nextCorner, nextLevel, nextPad;
    output Real west, south, right, upper;
  protected
    Real length, breadth, sizePad, landing, turn, side, pivot;
  equation
    landing=noEvent(if level>=n then 1 else 0);
    isPad=max(pad,landing);
    nextLevel=level+1-isPad;
    top=nextLevel*rise;
    sizePad=width+.32;
    length=noEvent(if landing>0 then depth elseif pad>0 then sizePad else run);
    breadth=noEvent(if landing>0 then span elseif pad>0 then sizePad else width);
    x=east+dx*length/2;
    y=north+dy*length/2;
    halfX=(abs(dx)*length+abs(dy)*breadth)/2;
    halfY=(abs(dy)*length+abs(dx)*breadth)/2;
    halfZ=top/2;
    nextCorner=corner+pad;
    side=noEvent(if route<0 then -1 else 1);
    turn=noEvent(if abs(route)>=3 and abs(nextCorner-2)<.5 then -side else side);
    nextDx=noEvent(if pad>0 then -dy*turn else dx);
    nextDy=noEvent(if pad>0 then dx*turn else dy);
    nextX=x+nextDx*length/2;
    nextY=y+nextDy*length/2;
    pivot=noEvent(floor(n*(corner+1)/(turns+1)));
    nextPad=noEvent(if isPad<=0 and corner<turns and abs(nextLevel-pivot)<.5 then 1 else 0);
    west=min(westBound,x-halfX);
    south=min(southBound,y-halfY);
    right=max(eastBound,x+halfX);
    upper=max(northBound,y+halfY);
    yaw=0;
  end Block;

  model Pickup "Keep the nominal carton setback on the last landing"
    input Real x, y, dx, dy, depth, baseCenter, baseHalfDepth, basePickup;
    output Real pickupE, pickupN, yaw;
  protected
    Real offset;
  equation
    offset=depth/2-(baseCenter+baseHalfDepth-basePickup);
    pickupE=x+dx*offset;
    pickupN=y+dy*offset;
    yaw=atan2(dy,dx);
  end Pickup;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.MovingCompany.Course.Catalog\">Catalog</a> defines
4096 lanes. <a href=\"modelica://RumPakStd.Worlds.MovingCompany.Course.Lane\">Lane</a>
varies flight geometry and handedness independently of carton dimensions. Use
<a href=\"modelica://RumPakStd.Worlds.MovingCompany.Course.FlightPlan\">FlightPlan</a>
to recover the route and bounds. Lane zero uses the imported stairs and serves as a
reference when comparing generated lanes.</p>
</html>"));
end Course;
