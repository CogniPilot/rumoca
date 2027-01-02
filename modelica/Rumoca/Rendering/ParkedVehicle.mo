// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package ParkedVehicle "Parked vehicle inference from a north-up aerial survey"
  model Pixel "Evidence from an sRGB byte triplet"
    input Real red, green, blue;
    output Real tone, pavement, dark, yellow, luminance;
  protected
    Real high, low;
  equation
    high = max(red,max(green,blue));
    low = min(red,min(green,blue));
    tone = noEvent(if green > 166 and red > 151 and blue > 140 then 1
      elseif green < 61 and red < 70 and blue < 82 then 2
      elseif red > 96 and red-green > 45 and red-blue > 30 then 3
      elseif blue > 95 and blue-green > 33 and blue-red > 28 then 4 else 0);
    pavement = noEvent(if green >= 76 and green < 204 and high-low < 35 then 1 else 0);
    dark = noEvent(if high < 73 then 1 else 0);
    yellow = noEvent(if red > 150 and green > 120 then max(0,min(red,green)-blue-20) else 0);
    luminance = 0.30*red + 0.55*green + 0.15*blue;
  end Pixel;

  model Sampling "Sample positions in metres on the oriented roof and pavement"
    input Real side, index;
    output Real minPixels, maxPixels, sideGap, endGap, hoodDepth, paintAcross,
      paintAlong, laneAlong, bodyAcross, bodyAlong, endAlong, border;
  equation
    minPixels = 13;
    maxPixels = 410;
    sideGap = 0.58;
    endGap = 1.65;
    hoodDepth = -0.25 + 0.40*index;
    paintAcross = 0.32*side;
    paintAlong = 0.38*index;
    laneAlong = 0.75*index;
    bodyAcross = 0.50*side;
    bodyAlong = 0.70*index;
    endAlong = 2.85*side;
    border = 50;
  end Sampling;

  model Roof "Roof dimensions from a connected oriented pixel component"
    input Real tone, pixels, meters, length, width;
    output Real accept, bus, bodyLength, bodyWidth, patchWidth, margin;
  protected
    Real fill;
  equation
    fill = pixels*meters^2/(length*width);
    bus = noEvent(if abs(tone-1) < 0.5 and length >= 6.1 and length < 13.5 and
      width >= 1.8 and width < 3.55 and fill > 0.62 then 1 else 0);
    accept = noEvent(if bus > 0 or (length >= 1.7 and length < 5.9 and width >= 0.9
      and width < 3.2 and fill > 0.38 and length > 1.18*width) then 1 else 0);
    bodyLength = noEvent(if bus > 0 then min(13,max(8,length+0.85)) else 4.35);
    bodyWidth = noEvent(if bus > 0 then 2.5 else 1.85);
    patchWidth = noEvent(if bus > 0 then 3 else 2.10);
    margin = noEvent((if bus > 0 then 9.25 else 4.25)/meters);
  end Roof;

  model Detection "A yellow end distinguishes a school bus from a white trailer"
    input Real bus, roofLength, paved, dark, leftYellow, rightYellow, confidence;
    output Real accept, direction, shift;
  protected
    Real hood;
  equation
    hood = max(leftYellow,rightYellow);
    accept = noEvent(if paved < 12 then 0
      elseif bus > 0 then (if confidence >= 0.62 and hood >= 350 and
        (dark >= 4 or hood >= 950) then 1 else 0)
      elseif confidence >= 0.60 and (dark > 0 or roofLength >= 3) then 1 else 0);
    direction = noEvent(if bus > 0 and leftYellow > rightYellow then -1 else 1);
    shift = noEvent(if bus > 0 then 0.42 else 0);
  end Detection;

  model Road "Exclude road corridors or conflicting cross streets"
    input Real distanceSquared, halfWidth, alignment, curb, roadLength;
    output Real exclude, steps;
  equation
    exclude = noEvent(if distanceSquared <= (halfWidth+3.5)^2 and
      (curb < 0.5 or abs(alignment) < 0.8) then 1 else 0);
    steps = noEvent(ceil(roadLength/0.65));
  end Road;

  model Contrast "Maximum channel difference from the inboard road surface"
    input Real difference;
    output Real changed;
  equation
    changed = noEvent(if difference > 52 then 1 else 0);
  end Contrast;

  model Curb "Search across the lane and regularize a bounded car to the curb"
    input Real halfWidth, paved, contrast, body, ends, confidence;
    output Real lane, inboard, middle, outboard, offset, accept, bodyLength, bodyWidth,
      search, inspect;
  equation
    lane = halfWidth - 3.7;
    inboard = halfWidth - 2.1;
    middle = halfWidth - 1.3;
    outboard = halfWidth - 0.5;
    offset = halfWidth - 1.21;
    search = noEvent(if paved >= 4 then 1 else 0);
    inspect = noEvent(if search > 0 and contrast > 0 and body >= 11 and ends <= 2 then 1 else 0);
    accept = noEvent(if inspect > 0 and confidence > 0.89 then 1 else 0);
    bodyLength = 4.35;
    bodyWidth = 1.85;
  end Curb;

  model Pair "Parking-row support and oriented footprint separation"
    input Real busA, busB, dx, dz, yawA, yawB, lengthA, lengthB;
    output Real inRow, overlap;
  protected
    Real distanceSquared, alignment, crossAxis, alongA, alongB, acrossA, acrossB;
    Real widthA, widthB;
  equation
    distanceSquared = dx^2 + dz^2;
    alignment = abs(cos(yawA-yawB));
    crossAxis = abs(sin(yawA-yawB));
    alongA = abs(dx*sin(yawA)-dz*cos(yawA));
    alongB = abs(dx*sin(yawB)-dz*cos(yawB));
    acrossA = abs(dx*cos(yawA)+dz*sin(yawA));
    acrossB = abs(dx*cos(yawB)+dz*sin(yawB));
    widthA = noEvent(if busA > 0 then 2.5 else 1.85);
    widthB = noEvent(if busB > 0 then 2.5 else 1.85);
    inRow = noEvent(if abs(busA-busB) < 0.5 and distanceSquared >= 4 and distanceSquared <= 24^2
      and (busA > 0 or (distanceSquared <= 15^2 and alignment >= 0.91 and alongA < 3))
      then 1 else 0);
    overlap = noEvent(if distanceSquared <= 14^2
      and 2*alongA < lengthA + alignment*lengthB + crossAxis*widthB + 0.2
      and 2*alongB < lengthB + alignment*lengthA + crossAxis*widthA + 0.2
      and 2*acrossA < widthA + alignment*widthB + crossAxis*lengthB + 0.2
      and 2*acrossB < widthB + alignment*widthA + crossAxis*lengthA + 0.2
      then 1 else 0);
  end Pair;

  model Appearance "Map a normalized sRGB roof sample and stable variant to a painted mesh"
    input Real bus, variant, red, green, blue;
    output Real shape, paintRed, paintGreen, paintBlue;
  equation
    shape = noEvent(if bus > 0 then 4 elseif variant<1.5 then 3 elseif variant<4.5 then 0
      elseif variant<6.5 then 1 else 2);
    // The paint floor is above the linear segment of the sRGB transfer.
    paintRed = noEvent(if bus > 0 then 1 else min(1,max(0.02,((red+0.055)/1.055)^2.4)));
    paintGreen = noEvent(if bus > 0 then 0.405 else min(1,max(0.02,((green+0.055)/1.055)^2.4)));
    paintBlue = noEvent(if bus > 0 then 0.013 else min(1,max(0.02,((blue+0.055)/1.055)^2.4)));
  end Appearance;

  model BusBody "Recess the underframe and reserve both ends for impact bars"
    input Real halfWidth(unit="m"),halfLength(unit="m");
    output Real skinEnd,frameWidth,frameLength,frameY,frameHeight;
    output Real bumperWidth,bumperDepth,bumperY,bumperHeight,bumperZ;
  equation
    // The surveyed length includes both bumpers. Keep the chassis end planes
    // behind the painted body, and overlap the frame with both impact bars.
    skinEnd = halfLength-0.14;
    frameWidth = 2*halfWidth-0.18;
    frameLength = 2*(skinEnd-0.13);
    frameY = 0.53;
    frameHeight = 0.53;
    bumperWidth = 2*halfWidth+0.03;
    bumperDepth = 0.36;
    bumperY = 0.455;
    bumperHeight = 0.32;
    bumperZ = halfLength-0.5*bumperDepth;
  end BusBody;

  model Chassis "Fit the chassis plane to four wheel contacts and elevate curbside cars"
    input Real track, axle, lf, rf, lr, rr, curb, pavementHeight;
    output Real across, along, height;
  equation
    across = ((rf-lf)+(rr-lr))/(4*track);
    along = ((rr-rf)+(lr-lf))/(4*axle);
    height = noEvent((lf+rf+lr+rr)/4 + (if curb > 0 then pavementHeight else 0));
  end Chassis;

  model Patch "Seven by nine centered samples across and along a vehicle"
    input Real column, row, luminance, curb, background;
    output Real u, v, value;
  protected
    Real intensity;
  equation
    u = 0.29*column - 0.87;
    v = 0.17*row - 0.68;
    intensity = noEvent(if curb > 0 then min(245,max(18,115+luminance-background)) else luminance);
    value = (intensity - 115)/90;
  end Patch;

  model TrainingScene "Draw a synthetic background, body, pose and distractor"
    input Real busDraw, lightDraw, asphaltDraw, bodyDraw, shadeDraw, sideDraw,
      shadowDraw, xDraw, yDraw, slopeDraw, obstacleDraw;
    output Real bus, asphalt, body, shade, side, shadow, dx, dy, slope, obstacle;
  equation
    bus = noEvent(if busDraw < 0.25 then 1 else 0);
    asphalt = 86 + 65*asphaltDraw;
    body = noEvent(if bus > 0 or lightDraw < 0.5 then 162 + 91*bodyDraw else 29 + 42*bodyDraw);
    shade = 20 + 38*shadeDraw;
    side = noEvent(if sideDraw < 0.5 then -1 else 1);
    shadow = 0.5 + 0.55*shadowDraw;
    dx = (xDraw-0.5)*0.22;
    dy = (yDraw-0.5)*0.21;
    slope = (slopeDraw-0.5)*0.44;
    obstacle = noEvent(floor(obstacleDraw*6));
  end TrainingScene;

  model Training "Vehicle, stripe, roof edge, vent, long shadow and clutter patches"
    input Real positive, bus, asphalt, body, shade, side, shadow, dx, dy, slope,
      obstacle, u, v, choice, noise;
    output Real luminance, randomize;
  protected
    Real x, y, outside, value;
  equation
    x = side*(u+dx+slope*v);
    y = abs(v+dy);
    outside = noEvent(if y > 0.52 or x < -0.47 or x > shadow then 1 else 0);
    randomize = noEvent(if (positive > 0 and outside > 0 and bus > 0) or
      (positive < 0.5 and abs(obstacle-4) < 0.5) then 1 else 0);
    value = noEvent(if positive > 0 then
        (if outside > 0 then (if bus > 0 and choice < 0.45 then 204 else asphalt)
        elseif x > 0.47 or (bus < 0.5 and y >= 0.19 and y < 0.34 and abs(x) < 0.35)
        then shade else body)
      elseif abs(obstacle-0) < 0.5 and abs(x) < 0.16 then body
      elseif abs(obstacle-1) < 0.5 and x < 0.36 then body
      elseif abs(obstacle-2) < 0.5 and abs(x) < 0.45 and y < 0.24 then body
      elseif abs(obstacle-3) < 0.5 and abs(x) < 0.46 then shade
      elseif abs(obstacle-4) < 0.5 and choice < 0.5 then body
      elseif abs(obstacle-5) < 0.5 and abs(x) < 0.75 and y < 0.47 then body
      else asphalt);
    luminance = value + (noise-0.5)*38;
  end Training;

  model Initial "Alternate positive and negative examples with centered uniform weights"
    input Real iteration, draw;
    output Real episodes, positive, encoder, decoder;
  equation
    episodes = 12000;
    positive = noEvent(1 - iteration + 2*floor(iteration/2));
    encoder = (draw-0.5)*0.32;
    decoder = draw-0.5;
  end Initial;

  model Weight "One encoder or bias update, with unit feature for bias"
    input Real value, delta, feature;
    output Real adjusted;
  equation
    adjusted = value + delta*feature;
  end Weight;

  model Sample "One of ten shared tanh units and its cross-entropy update"
    input Real x[63], weight[63], bias, decoder, step;
    output Real hidden, delta, nextDecoder;
  equation
    hidden = tanh(sum(weight[j]*x[j] for j in 1:63) + bias);
    delta = step*decoder*(1 - hidden^2);
    nextDecoder = decoder + step*hidden;
  end Sample;

  model Probability "Binary parked vehicle score and negative loss derivative"
    input Real hidden[10], decoder[10], offset, target, iteration;
    output Real score, step, nextOffset;
  equation
    score = 1 / (1 + exp(-offset-sum(decoder[i]*hidden[i] for i in 1:10)));
    step = 0.035*(target-score)/(1+iteration/6000);
    nextOffset = offset+step;
  end Probability;
  annotation(Documentation(info="<html>
<p>Supply an sRGB byte triplet to <code>Pixel</code>. The thresholds use a 0 to 255 range, so
normalized inputs would classify even white as dark. The resulting flags describe visual
evidence for the placement heuristic.</p>
</html>"));
end ParkedVehicle;
