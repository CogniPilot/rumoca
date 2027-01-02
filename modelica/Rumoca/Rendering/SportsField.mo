// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package SportsField "Survey-derived football pitch inside a running track"
  model Evidence "Identify running surface and infield in an sRGB survey"
    input Real red, green, blue;
    output Real track, grass;
  equation
    track = noEvent(if red > 100 and red-green > 25 and red-blue > 35 and green-blue > 3
      then 1 else 0);
    grass = noEvent(if green-red > 8 and green-blue > 10 then 1 else 0);
  end Evidence;

  model Layout "Fit a rounded rectangle to a connected track and verify painted turf"
    input Real area, length, width "Projected area in m2 and principal spans in m";
    input Real turf, endContrast, sideContrast "Grass fraction and symmetric line evidence";
    output Real candidate, accepted, endLow, endHigh, sideLow, sideHigh;
    output Real radius, band, lanes, margin, lift;
  protected
    Real perimeter, fraction;
  equation
    fraction = area/max(1,length*width);
    candidate = noEvent(if length >= 86 and length <= 210 and width >= 58 and width <= 125
      and length > 1.2*width and fraction > 0.08 and fraction < 0.30 then 1 else 0);
    // Area removed by insetting a convex track by d is perimeter*d - pi*d^2.
    radius = 0.40*width;
    perimeter = 2*(length+width) + (2*3.141592653589793-8)*radius;
    band = 2*area/max(1,perimeter+sqrt(max(0,perimeter^2-4*3.141592653589793*area)));
    lanes = noEvent(max(2,min(9,floor(band/1.22+0.5))));
    endLow = max(40,0.34*length);
    endHigh = min(62,length/2-band-3);
    sideLow = max(20,0.27*width);
    sideHigh = min(44,width/2-band-5);
    accepted = noEvent(if candidate > 0 and turf > 0.72 and band >= 2.5 and band <= 11.5
      and endContrast > 9 and sideContrast > 9 then 1 else 0);
    margin = 1.0;
    lift = 0.045;
  end Layout;

  model Paint "Metric survey coordinates, regulatory markings and running lanes"
    input Real along, across "Metres relative to track centre";
    input Real length, width, radius, band, lanes "Track envelope";
    input Real goalLine, touchLine "Measured pitch half spans";
    output Real red, green, blue, alpha "sRGB and coverage in byte units";
  protected
    Real x, y, qx, qy, depth, lane, laneInk, line;
    Real toGoal, toSide, centreDistance, spotDistance, cornerDistance;
    Real box, goal, outerLines, arcs, paint, stripe;
  equation
    x = abs(along);
    y = abs(across);
    qx = x - length/2 + radius;
    qy = y - width/2 + radius;
    depth = radius-sqrt(max(qx,0)^2+max(qy,0)^2)-min(max(qx,qy),0);
    lane = depth*lanes/band;
    laneInk = noEvent(if abs(lane-floor(lane+0.5))*band/lanes < 0.065 or
      (across > 0 and abs(along-0.55*goalLine) < 0.09) then 1 else 0);
    alpha = noEvent(if depth >= 0 then 255 else 0);
    line = 0.095;
    toGoal = goalLine-x;
    toSide = touchLine-y;
    centreDistance = sqrt(x^2+y^2);
    spotDistance = sqrt((toGoal-11)^2+y^2);
    cornerDistance = sqrt(toGoal^2+toSide^2);
    outerLines = noEvent(if min(toGoal,toSide) >= -line and
      (min(toGoal,toSide) <= line or x <= line) then 1 else 0);
    box = noEvent(if toGoal >= 0 and
      (abs(max(toGoal-16.5,y-20.16)) <= line or abs(max(toGoal-5.5,y-9.16)) <= line)
      then 1 else 0);
    goal = noEvent(if toGoal <= 0 and abs(max(-toGoal-2.2,y-3.66)) <= line then 1 else 0);
    arcs = noEvent(if abs(centreDistance-9.15) <= line or centreDistance < 0.22
      or spotDistance < 0.22 or (toGoal >= 16.5 and abs(spotDistance-9.15) <= line)
      or (toGoal >= 0 and toSide >= 0 and abs(cornerDistance-1) <= line) then 1 else 0);
    paint = max(max(outerLines,arcs),max(box,goal));
    stripe = noEvent(floor(18*toGoal/goalLine)-2*floor(9*toGoal/goalLine));
    red = noEvent(if depth < band then 163+49*laneInk
      elseif paint > 0 then 230 else 61+5*stripe);
    green = noEvent(if depth < band then 79+85*laneInk
      elseif paint > 0 then 235 else 106+7*stripe);
    blue = noEvent(if depth < band then 59+81*laneInk
      elseif paint > 0 then 213 else 54+4*stripe);
  end Paint;
  annotation(Documentation(info="<html>
<p>The color thresholds in <code>Evidence</code> expect sRGB byte values. For example, grass
requires green to exceed red by more than 8 and blue by more than 10. <code>Layout</code> uses
the mapped area to fit the track.</p>
</html>"));
end SportsField;
