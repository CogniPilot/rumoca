within Rumoca.GUI;
package Instruments "Continuous flight display projections in logical pixels"
  model HeadingStrip "Wrap heading at north and pin a selected course to the visible strip"
    input Real heading, reference, step, spacing, center, count, margin;
    output Real current, referenceX;
  protected
    Real rounded, error, limit;
  equation
    rounded = noEvent(sign(heading)*floor(abs(heading) + 0.5));
    current = noEvent(rounded - 360*floor(rounded/360));
    error = noEvent(reference - heading - 360*floor((reference - heading + 180)/360));
    limit = count*step + margin;
    referenceX = center + spacing*max(-limit, min(limit, error));
  end HeadingStrip;

  model HeadingMark "A major or minor tick relative to the nearest graduation"
    input Real heading, step, spacing, center, index, majorStep;
    input Real majorHeight, minorHeight;
    output Real x, tick, label, major;
  protected
    Real mark, nearest;
  equation
    nearest = noEvent(sign(heading)*floor(abs(heading)/step + 0.5));
    mark = (nearest + index)*step;
    x = center + (mark - heading)*spacing;
    major = noEvent(if abs(mark - majorStep*floor(mark/majorStep)) < 1e-6 then 1 else 0);
    tick = noEvent(if major > 0 then majorHeight else minorHeight);
    label = noEvent(floor((mark - 360*floor(mark/360))/majorStep));
  end HeadingMark;

  model VerticalStrip "Boxed airspeed or altitude and selected reference in display units"
    input Real reading, numerator, denominator, step, spacing, reference;
    input Real x, y, width, left, count, margin, size, threshold, smallSize;
    output Real value, side, center, referenceY, font;
  protected
    Real offset, limit;
  equation
    value = reading*numerator/denominator;
    side = noEvent(if left > 0 then -1 else 1);
    center = x + side*width/2;
    offset = (value - reference)*spacing/step;
    limit = spacing*count + margin;
    referenceY = y + max(-limit, min(limit, offset));
    font = noEvent(if value >= threshold then smallSize else size);
  end VerticalStrip;

  model VerticalMark "Leave the value window free of ticks and tick labels"
    input Real value, step, spacing, index, center, unsigned, height, inset, clearance;
    output Real mark, y, visible, label;
  protected
    Real offset, nearest;
  equation
    nearest = noEvent(sign(value)*floor(abs(value)/step + 0.5));
    mark = (nearest - index)*step;
    offset = (value - mark)*spacing/step;
    y = center + offset;
    visible = noEvent(if unsigned > 0 and mark < 0 or abs(offset) < height/2 - inset then 0 else 1);
    label = noEvent(if abs(index - 2*floor(index/2)) < 0.5 and abs(offset) > height/2 + clearance then visible else 0);
  end VerticalMark;

  model BankPoint "Rotate in physical instrument units, then convert to texture coordinates"
    input Real originX, originY, dx, dy, aspect, bank;
    output Real x, y, sine, cosine;
  equation
    sine = sin(-bank);
    cosine = cos(-bank);
    x = originX + cosine*dx - sine*dy/aspect;
    y = originY + sine*dx*aspect + cosine*dy;
  end BankPoint;

  model PitchMark "True horizon, dashed negative pitch and upright positive pitch"
    input Real pitch, step, index, height, horizon, spacing;
    input Real extent, span, gap, hook, dashes, extra, duty;
    output Real y, outerX, hookY, stride, dash, label, broken;
  protected
    Real rung;
  equation
    rung = noEvent(sign(pitch)*floor(abs(pitch)/step + 0.5) + index);
    y = height*(horizon - 0.5 - spacing*rung);
    outerX = noEvent(if abs(rung) < 0.5 then extent else span);
    hookY = noEvent(y + hook*sign(rung));
    stride = (outerX - gap + extra)/dashes;
    dash = stride*duty;
    label = abs(rung)*step;
    broken = noEvent(if rung < 0 then 1 else 0);
  end PitchMark;

  model AttitudeMark "Pitch limits of a self-contained artificial horizon"
    input Real pitch, limit, step, index, scale, horizon, tick;
    output Real y, span, label;
  equation
    y = (max(-limit, min(limit, pitch)) + index*step)*scale;
    span = noEvent(if abs(index) < 0.5 then horizon else tick);
    label = -index*step;
  end AttitudeMark;

  model Velocity "Flight path marker in normalized display coordinates"
    input Real speed, minimum, horizontal, vertical, width, height;
    output Real x, y, visible;
  equation
    x = width*horizontal;
    y = height*vertical;
    visible = noEvent(if speed > minimum then 1 else 0);
  end Velocity;

  model ApproachBars "Independent localizer and glide path validity and deflection"
    input Real x, y, span, lateral, vertical, horizontal, downward;
    input Real localizer, glide;
    output Real barX, barY, left, right, top, bottom, showLoc, showGs, active;
  equation
    barX = x + horizontal*lateral;
    barY = y - downward*vertical;
    left = x - span;
    right = x + span;
    top = y - span;
    bottom = y + span;
    showLoc = noEvent(if localizer > 0 then 1 else 0);
    showGs = noEvent(if glide > 0 then 1 else 0);
    active = max(showLoc, showGs);
  end ApproachBars;

  model ChartDistance "Select nautical chart coverage from the local map origin"
    input Real east(unit="m"), north(unit="m");
    output Real distance(unit="m");
  equation
    distance = sqrt(east*east + north*north);
  end ChartDistance;

  model ChartBearing "True compass heading in a local frame aligned with a departure course"
    input Real heading(unit="deg"), course(unit="rad");
    output Real bearing(unit="deg");
  protected
    Real angle(unit="deg");
  equation
    angle = heading + course*57.29577951308232;
    bearing = noEvent(angle - 360*floor(angle/360));
  end ChartBearing;

  model ChartFrame "Chart scale and track-up rotation shared by imagery, ownship and traffic"
    input Real heading, trackUp, rangeNm;
    output Real rotation(unit="rad"), radius(unit="m");
  equation
    rotation = noEvent(if trackUp > 0 then heading*0.017453292519943295 else 0);
    radius = rangeNm*1852;
  end ChartFrame;

  model RosePoint "Compass bearing clockwise from north"
    input Real x, y, bearing, radius, rotation;
    output Real px, py;
  protected
    Real angle;
  equation
    angle = bearing*0.017453292519943295 - rotation;
    px = x + radius*sin(angle);
    py = y - radius*cos(angle);
  end RosePoint;

  model ChartContact "Pin off-screen traffic to the edge, where its arrow shows true bearing"
    input Real east, north, heading, radius, rotation, x, y, pixels, clipX, clipY, trail;
    output Real px, py, tailX, tailY, clipped, angle;
  protected
    Real dx, dy, ratio;
  equation
    dx = (cos(rotation)*east - sin(rotation)*north)*pixels/radius;
    dy = -(sin(rotation)*east + cos(rotation)*north)*pixels/radius;
    ratio = max(1, max(abs(dx)/clipX, abs(dy)/clipY));
    px = x + dx/ratio;
    py = y + dy/ratio;
    clipped = noEvent(if ratio > 1 then 1 else 0);
    angle = noEvent(if clipped > 0 then atan2(dx, -dy) else heading*0.017453292519943295 - rotation);
    tailX = px - sin(angle)*trail;
    tailY = py + cos(angle)*trail;
  end ChartContact;

  model StoreStatus "Shared weapon status and threat priority for the simulation"
    input Real count, lock, incoming, tracked;
    output Real status "Empty, ready, acquiring, locked";
    output Real threat "Clear, tracked, incoming";
  equation
    status = noEvent(if count < 1 then 0 elseif lock >= 1 then 3 elseif lock > 0 then 2 else 1);
    threat = noEvent(if incoming > 0 then 2 elseif tracked > 0 then 1 else 0);
  end StoreStatus;

  model ConditionBar "Clip component status to the authored full-scale value"
    input Real reading, full, width;
    output Real extent, caution;
  equation
    extent = width*max(0, min(1, reading/full));
    caution = noEvent(if reading < full then 1 else 0);
  end ConditionBar;

  model RimKey "Soft key positions run clockwise from the top left"
    input Real index, count, width, height, start, spacing, insetX, insetY;
    output Real x, y;
  protected
    Real side, position;
  equation
    side = noEvent(floor(4*index/count));
    position = start + spacing*(index - side*count/4);
    x = noEvent(if side < 1 then position elseif side < 2 then width - insetX
      elseif side < 3 then width - position else insetX);
    y = noEvent(if side < 1 then insetY elseif side < 2 then position
      elseif side < 3 then height - insetY else height - position);
  end RimKey;

  model FlightPad "Circular travel of a touch stick and the four directional pressures"
    input Real pointerX, pointerY, left, top, width;
    output Real thumbX, thumbY, west, east, north, south;
  protected
    Real dx, dy, radius, distance, x, y;
    constant Real dead=0.1;
  equation
    dx = pointerX - left - width/2;
    dy = pointerY - top - width/2;
    radius = 0.37*max(0,width);
    distance = max(1e-9,max(radius,sqrt(dx*dx + dy*dy)));
    x = dx/distance;
    y = dy/distance;
    thumbX = radius*x;
    thumbY = radius*y;
    west = max(0,(-x - dead)/(1 - dead));
    east = max(0,(x - dead)/(1 - dead));
    north = max(0,(-y - dead)/(1 - dead));
    south = max(0,(y - dead)/(1 - dead));
  end FlightPad;

  model FlightTrim "One detent at a time from the last quantized trim, including repeat and reset"
    input Real command(unit="rad"), gain(unit="deg"), limit(unit="deg"), positive, negative, reset;
    output Real value(unit="rad"), degrees(unit="deg");
  protected
    constant Real radians=3.141592653589793/180;
    Real count;
  equation
    count = noEvent(floor(command/(radians*gain) + 0.5)) + positive - negative;
    degrees = noEvent(if reset > 0 then 0 else max(-limit,min(limit,count*gain)));
    value = radians*degrees;
  end FlightTrim;

  model FlightAxis "Angular command around the session's own loaded trim point"
    input Real neutral(unit="rad"), gain(unit="deg"), positive, negative;
    output Real command(unit="rad");
  equation
    command = neutral + gain*(3.141592653589793/180)*(positive - negative);
  end FlightAxis;

  model FlightPower "Throttle ramp, cutoff interlock and independent wheel brake latch"
    input Real throttle, gain, limit, dt, positive, negative, cutoff, brake, parking;
    output Real power, speedBrakes, wheelBrakes;
  equation
    power = noEvent(if cutoff > 0 then 0 else min(limit,max(0,throttle + gain*dt*(positive-negative))));
    speedBrakes = brake;
    wheelBrakes = max(parking,brake);
  end FlightPower;

  model PanelPointer "Pointer ray in the canvas and a flyout kept inside the viewport"
    input Real clientX, clientY, canvasX, canvasY, width, height, viewportWidth, viewportHeight;
    output Real rayX, rayY, left, top;
  equation
    rayX = 2*(clientX-canvasX)/max(1,width)-1;
    rayY = 1-2*(clientY-canvasY)/max(1,height);
    left = max(0,min(clientX+12,viewportWidth-315));
    top = max(0,min(clientY+20,viewportHeight-48));
  end PanelPointer;

  model TowerExchange "Latch a request once, keep a complete exchange on frequency and discard missed calls"
    input Real trigger, observed, request, current, receiving, elapsed, lead, count, volume;
    output Real admitted, selected, speaker, gain;
  protected
    constant Real duration(unit="s")=13.5;
    Real restarted, available, pending;
  equation
    restarted = noEvent(if trigger < observed or elapsed < 0 then 1 else 0);
    available = noEvent(if current < 1 or elapsed >= duration or restarted > 0 then 1 else 0);
    pending = noEvent(if trigger > 0 and abs(trigger-observed) > 0.5 and request >= 1 and request <= count then 1 else 0);
    admitted = noEvent(if receiving > 0 then pending*available else 0);
    selected = noEvent(if admitted > 0 then request else if receiving <= 0 or restarted > 0 or elapsed > duration then 0 else current);
    speaker = noEvent(if selected < 1 then 0 else if admitted > 0 or elapsed < lead then 1 else 2);
    gain = noEvent(if selected > 0 then max(0,min(1,volume/100)) else 0);
  end TowerExchange;

  model FlightStart "Selecting a practice scenario twice returns to the runway"
    input Real selected, choice;
    output Real destination;
  equation
    destination = noEvent(if abs(choice-selected) < 0.5 then 0 else choice);
  end FlightStart;

  model FlightReadout "Aircraft state in the units declared by the cockpit readouts"
    input Real airspeed, altitude, aboveAirport, haveAltitude, haveMach, exhaust, damage, airspeedFactor, altitudeFactor;
    output Real speed, height, afterburner, damagePercent, showDamage, showMach, useMsl;
  equation
    speed = airspeed*airspeedFactor;
    useMsl = haveAltitude;
    height = noEvent(if useMsl > 0 then altitude else aboveAirport)*altitudeFactor;
    showMach = haveMach;
    showDamage = noEvent(if damage > 0 then 1 else 0);
    afterburner = noEvent(if exhaust > 0.505 then 1 else 0);
    damagePercent = noEvent(floor(100*damage + 0.5));
  end FlightReadout;

  model FlightSurface "Whole degrees of surface travel on the cockpit status strip"
    input Real extension, leadingEdge, airBrake, throttle, flapFactor, leverFactor, mainLoad;
    output Real trailing, leading, brakeAngle, showBrake, power, wheelsLoaded;
  protected
    constant Real degrees=180/3.141592653589793;
  equation
    trailing = noEvent(floor(extension*flapFactor + 0.5));
    leading = noEvent(floor(leadingEdge*degrees + 0.5));
    brakeAngle = noEvent(floor(airBrake*degrees + 0.5));
    showBrake = noEvent(if airBrake > 0.01 then 1 else 0);
    wheelsLoaded = noEvent(if mainLoad > 0 then 1 else 0);
    power = noEvent(floor(throttle*leverFactor + 0.5));
  end FlightSurface;

  model PanelAddress "One-based panel bus address, zero for parts outside the declared banks"
    input Real number, keys, lamps, transports, lens, transport;
    output Real slot;
  equation
    slot = noEvent(if transport>0 then
        (if number>=0 and number<transports then keys+lamps+1+number else 0)
      elseif lens>0 then (if number>=0 and number<lamps then keys+1+number else 0)
      elseif number>=1 and number<=keys then number else 0);
  end PanelAddress;

  model PanelGesture "A tap activates the same control on release. A held switch has already acted"
    input Real pressed, hit, held, startX, startY, endX, endY, tapRadius;
    output Real selected;
  protected
    Real dx, dy;
  equation
    dx = endX-startX;
    dy = endY-startY;
    selected = noEvent(if pressed>0 and abs(hit-pressed)<0.5 and held<=0 and
      dx*dx+dy*dy<tapRadius*tapRadius then pressed else 0);
  end PanelGesture;

  model KeyTravel "Local stroke direction of a key or its lettering, evaluated when binding the mesh"
    input Real slot, firstSwitch, lastSwitch, legend, transport;
    output Real dy, dz;
  protected
    Real onConsole;
  equation
    // Console legends are printed on the fixed panel. Bezel legends move with the cap.
    onConsole = noEvent(if transport > 0 or (slot >= firstSwitch and slot <= lastSwitch) then 1 else 0);
    dy = noEvent(if legend > 0 then 0 else -onConsole);
    dz = onConsole - 1;
  end KeyTravel;

  model DisplayLayer "Image, backdrop and material level for one cockpit surface"
    input Real hud, console, screen, panelDue, changed;
    input Real powered, panelTest, screenTest, cameraPage, chartPage, simple, gamePage;
    input Real symbol, dimmer, flood, screenLevel, minimum, base, dimScale, floodScale;
    output Real paint, brightness, live, pattern, labels, video, chart;
  protected
    Real testing;
  equation
    paint = noEvent(if hud>0 or (panelDue>0 and (console<=0 or changed>0)) then 1 else 0);
    brightness = noEvent(if hud>0 then symbol
      elseif screen>0 then screenLevel
      elseif console>0 then base+dimmer*dimScale+flood*floodScale
      else max(dimmer,minimum));
    testing = max(panelTest,screenTest);
    live = noEvent(if screen>0 and powered>0 and testing<=0 then 1 else 0);
    pattern = noEvent(if screen>0 and powered>0 and testing>0 then 1 else 0);
    labels = noEvent(if pattern>0 or (live>0 and (simple<=0 or gamePage>0)) then 1 else 0);
    video = live*cameraPage;
    chart = live*chartPage;
  end DisplayLayer;

  model ConsoleKnob "Knob and label centres plus the separator on a console strip"
    input Real row, top, spacing, captionOffset, valueOffset, separatorHeight;
    output Real knobY, labelY, valueY, dividerY;
  equation
    knobY = top + row*spacing;
    labelY = knobY - captionOffset;
    valueY = knobY + valueOffset;
    dividerY = noEvent(floor(knobY - spacing/2) - floor(separatorHeight/2));
  end ConsoleKnob;

  model ConsoleRow "Key owning a texture hit, clipped to the first and last visible knob"
    input Real v, height, top, spacing, first;
    output Real count, key;
  equation
    count = noEvent(max(1, floor((height - top)/spacing) + 1));
    key = noEvent(first + max(0, min(count - 1, floor((v*height - top)/spacing + 0.5))));
  end ConsoleRow;

  model NumberValue "Convert and optionally round circular readouts before wrapping"
    input Real reading, factor, divisor, period, unsigned;
    output Real value;
  protected
    Real raw, rounded;
  equation
    raw = noEvent(if unsigned > 0 then max(0,reading*factor/divisor) else reading*factor/divisor);
    rounded = noEvent(sign(raw)*floor(abs(raw) + 0.5));
    value = noEvent(if period > 0 then rounded - period*floor(rounded/max(1, period)) else raw);
  end NumberValue;

  model HelmetReference "Conformal flight data fades in as the pilot looks away from the glass"
    input Real width, height, look, fadeStart, fadeEnd, span, fraction;
    input Real textSize, tapeFraction, tapeBelow, heading, tapeSpan, tickStep, extent;
    output Real opacity, x, y, size, tapeY, spacing, bearing, first, last, stripWidth, nearest, current;
  protected
    Real t;
  equation
    t = max(0, min(1, (abs(look) - fadeStart)/(fadeEnd - fadeStart)));
    opacity = t*t*(3 - 2*t);
    x = width/2;
    y = height/2;
    stripWidth = min(width*fraction, span);
    size = min(textSize, width/25);
    tapeY = y + min(height*tapeFraction, tapeBelow);
    spacing = stripWidth/tapeSpan;
    bearing = noEvent(heading - 360*floor(heading/360));
    first = noEvent(-floor((extent - bearing)/tickStep)*tickStep);
    last = noEvent(floor(bearing + extent));
    nearest = noEvent(floor(bearing/tickStep + 0.5));
    current = noEvent(floor(bearing + 0.5) - 360*floor((bearing + 0.5)/360));
  end HelmetReference;

  model HelmetContact "Contact identity, cue and nameplate clearance in the observed formation"
    input Real observer, ownTeam, target, lock, missiles, armed, cockpit;
    input Real seat, team, health, measured;
    output Real symbol "0 friendly, 1 other, 2 tracking, 3 locked";
    output Real marker, label, lift;
  protected
    Real active, selected;
  equation
    active = noEvent(if abs(seat-observer)>0 and health > 0 then 1 else 0);
    selected = noEvent(if abs(target-seat)<0.5 then 1 else 0);
    symbol = noEvent(if abs(team-ownTeam)<0.5 then 0 else if selected < 1 then 1
      else if lock >= 1 and missiles > 0 then 3 else 2);
    marker = noEvent(if active > 0 and measured > 0 and armed > 0 and
      (cockpit > 0 or selected > 0) then 1 else 0);
    label = noEvent(if active > 0 and cockpit < 1 then 1 else 0);
    lift = noEvent(if selected > 0 and armed > 0 then 59 else 34);
  end HelmetContact;

  model HelmetFrame "Enable the conformal display for a live pilot with a usable viewport"
    input Real cockpit, armed, health, finished, width, height;
    output Real visible;
  equation
    visible = noEvent(if cockpit > 0 and armed > 0 and health > 0 and finished < 1
      and min(width,height) > 0 then 1 else 0);
  end HelmetFrame;

  model HelmetMarker "Project a clip-space contact or pin its bearing clear of the control dock"
    input Real clipX, clipY, clipW, width, height, inset, friendly;
    input Real dock, right, top;
    output Real x, y, arrow, angle, visible;
  protected
    Real cx, cy, dx, dy, edge, pointX, pointY, divisor, behind;
  equation
    cx = width/2;
    cy = height/2;
    dx = cx*clipX;
    dy = -cy*clipY;
    edge = max(abs(dx)/max(1e-9, cx - inset), abs(dy)/max(1e-9, cy - inset));
    arrow = noEvent(if clipW > 0 and edge <= clipW then 0 else 1);
    visible = noEvent(if cx <= inset or cy <= inset or arrow > 0 and friendly > 0 then 0 else 1);
    behind = noEvent(if arrow > 0 and edge < 1e-6 then 1 else 0);
    divisor = noEvent(if arrow > 0 then max(1e-6, edge) else max(1e-12, clipW));
    pointX = noEvent(if behind > 0 then cx else cx + dx/divisor);
    pointY = noEvent(if behind > 0 then height - inset else cy + dy/divisor);
    x = pointX;
    y = noEvent(if arrow > 0 and dock > 0 and pointX < right + inset and pointY > top - inset
      then max(inset, top - inset) else pointY);
    angle = noEvent(if behind > 0 then 1.5707963267948966 else atan2(dy, dx));
  end HelmetMarker;

  model ReferenceBox "Speed and altitude window beside a head-relative crosshair"
    input Real x, side, stripWidth, size, characters;
    output Real center, dx, dy;
  equation
    center = x + side*(stripWidth/2 - 2.1*size);
    dx = size*max(2, 0.4*characters + 0.28);
    dy = size*0.77;
  end ReferenceBox;

  model SightLabel "Try successive label rows above and below the contact, avoiding the dock"
    input Real x, y, width, height, radius, size, characters, index, dock, right, top;
    output Real px, py, halfWidth, stride, valid;
  protected
    Real row, gap;
  equation
    halfWidth = characters*size*0.4 + 5;
    px = max(halfWidth + 4, min(width - halfWidth - 4, x));
    stride = size + 5;
    row = noEvent(floor(index/2));
    gap = radius + size + stride*row;
    py = noEvent(if index - 2*row < 0.5 then y + gap else y - gap);
    valid = noEvent(if width < 2*halfWidth + 8 or py < stride/2 or py > height - stride/2 or
      dock > 0 and px - halfWidth < right and py + stride/2 > top then 0 else 1);
  end SightLabel;

  model StrokeStyle "Dark adjoining edges under visor marks"
    input Real width, opacity, outlineWidth, outlineOpacity;
    output Real edgeWidth, edgeOpacity;
  equation
    edgeWidth = width + outlineWidth;
    edgeOpacity = opacity*outlineOpacity;
  end StrokeStyle;
end Instruments;
