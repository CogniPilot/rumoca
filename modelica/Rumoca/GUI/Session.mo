within Rumoca.GUI;
package Session "Projections shared by the desktop and browser session controls"
  model ControlFace "Order the two keys and endpoint labels in the direction of slider travel"
    input Real axis, lever, positiveLeft, precision;
    output Real slider, spring, reverseKeys, leftEnd, rightEnd, increment;
  equation
    slider = max(axis,lever);
    spring = axis;
    reverseKeys = slider*(1-positiveLeft);
    leftEnd = positiveLeft;
    rightEnd = 1-leftEnd;
    increment = 10.0^(-precision);
    annotation(Documentation(info="<html>
<p>The precision sets the slider increment as a power of ten. For two decimal places the
increment is 0.01. The positive-left flag determines which endpoint appears on the left.</p>
</html>"));
  end ControlFace;

  model EffectsLevel "Mute session effects independently of the music transport"
    input Real live, foreground, enabled, volume;
    output Real listening, gain, playing;
  equation
    listening = live*foreground;
    gain = listening*enabled*max(0,min(1,volume/100));
    playing = noEvent(if gain>0 then 1 else 0);
  end EffectsLevel;

  model SceneSurface "A water datum also supplies a local water plane on land. Only open water offers waves"
    input Real ocean, hasDatum, datum(unit="m"), grid;
    output Real water, level(unit="m"), showGrid;
  equation
    water = max(ocean,hasDatum);
    level = noEvent(if hasDatum>0 then datum else 0);
    showGrid = grid*(1-water);
    annotation(Documentation(info="<html>
<p>A supplied datum places the water plane at that height in metres. Without a datum the
reference level is zero. The grid is suppressed when either the ocean or the datum provides
water.</p>
</html>"));
  end SceneSurface;

  model SwitchStart "Seed a switch or parked hold from its launch readout when available"
    input Real initialLevel,known,reading;
    output Real command;
  equation
    command=noEvent(if known<=0 then initialLevel elseif reading>.5 then 1 else 0);
  end SwitchStart;

  model CommandCheck "Test the requested transition against one observed command limit"
    input Real requested,switchingOn,reading,maximum;
    output Real rejected;
  equation
    rejected=noEvent(if reading>maximum and abs(requested-switchingOn)<.5 then 1 else 0);
  end CommandCheck;

  model CommandWarning "Keep a rejected command audible and retrigger on each subsequent rejection"
    input Real priorSequence,priorRemaining(unit="s"),elapsed(unit="s"),activate;
    output Real sequence,remaining(unit="s"),trigger;
  equation
    sequence=priorSequence+activate;
    remaining=noEvent(if activate>0 then 2 else max(0,priorRemaining-elapsed));
    trigger=noEvent(if remaining>0 then sequence+1 else 0) "One is reserved for the aircraft's own alert";
  end CommandWarning;

  model ControlPress "One press of a toggle, request counter or latchable momentary control"
    input Real level "Previous command, or the latch state for a momentary control";
    input Real counting, momentary, parked, latchTap;
    output Real value;
  equation
    value = noEvent(if latchTap > 0 then 1 - level
      elseif momentary > 0 then (if parked > 0 then 0 else level)
      elseif counting > 0 then level + 1 else 1 - level);
  end ControlPress;

  model ControlGate "The same adjustment state drives command interlocks, keyboard shortcuts and touch controls"
    input Real level,hasRequirement,requiredLevel,inhibitorLevel;
    input Real hasFeedback,feedbackKnown,feedback;
    output Real blocker "Zero for an available control, one for its requirement, two for its inhibitor";
    output Real command,pressed;
    output Real notice "Zero-based index in SessionLegend.controlNotices";
  equation
    blocker=noEvent(if hasRequirement>0 and abs(requiredLevel)<=0 then 1
      elseif abs(inhibitorLevel)>0 then 2 else 0);
    command=noEvent(if blocker>0 then 0 else level);
    pressed=noEvent(if command>0.5 then 1 else 0);
    notice=noEvent(if blocker>0 then blocker elseif pressed<=0 or hasFeedback<=0 then 0
      elseif feedbackKnown<=0 then 5 elseif feedback>0 then 4 else 3);
  end ControlGate;

  model ChoiceChange "Resolve a selector at restore or edit time. Indices start at one, zero means absent"
    input Real saved, requested, initialChoice, launchAllowed, editing;
    input Real peer, peerInitial "On restore only the dependent selector receives its peer";
    input Real unavailableChoice "Alternative when this vehicle lacks the requested service";
    output Real selected, replacement, fallback;
  protected
    Real prior, candidate, conflict;
  equation
    prior = noEvent(if saved > 0 then saved else initialChoice);
    candidate = noEvent(if editing > 0 or (launchAllowed > 0 and requested > 0) then requested else prior);
    conflict = noEvent(if peer > 0 and abs(candidate-peer) < 0.5 then 1 else 0);
    selected = noEvent(if conflict > 0 and editing <= 0 then
        (if abs(initialChoice-peer) < 0.5 then peerInitial else initialChoice)
        else candidate);
    replacement = noEvent(if conflict > 0 and editing > 0 then prior else 0);
    fallback = noEvent(if unavailableChoice > 0 then unavailableChoice else initialChoice);
  end ChoiceChange;

  model ChoiceAccess "Availability of a stored choice and of selectors controlled by its effective value"
    input Real needsLayer, connected, permits, fallbackPermits;
    output Real offered, enabled;
  equation
    offered = noEvent(if needsLayer>0 and connected<=0 then 0 else 1);
    enabled = noEvent(if offered>0 then permits else fallbackPermits);
  end ChoiceAccess;

  model Relaunch "Keep a local roster at an eligible start and only carry over a compatible physics model"
    input Real sameEntity, inFormation, seatAvailable;
    input Real overrideSelected, tierAvailable;
    output Real formation, carryTier;
  equation
    formation = noEvent(if sameEntity>0 and seatAvailable>0 then inFormation else 0);
    carryTier = noEvent(if sameEntity>0 and tierAvailable>0 then overrideSelected else 0);
  end Relaunch;

  model ChoiceAdvance "One-based next selector candidate. Missing or empty choices use index zero"
    input Real current, count, skipped;
    output Real nextChoice;
  equation
    nextChoice = noEvent(if count>0 then 1+current+skipped-count*floor((current+skipped)/max(1,count)) else 0);
  end ChoiceAdvance;

  model WaveScope "Use measured hull and wake fields when present, otherwise show the combined surface"
    input Real showSamples, showWind, showSwell, showNear, showContours;
    input Real hasHulls, hasWake;
    output Real samples, wind, swell, near, contours, surface;
  equation
    samples = showSamples*hasHulls;
    wind = showWind;
    swell = showSwell;
    near = showNear*hasWake;
    contours = showContours*hasWake;
    surface = noEvent(if samples+wind+swell+near+contours>0 then 0 else 1);
  end WaveScope;

  model InspectionMode "Reveal a selected measurement, retaining any wave mode that already displays it"
    input Real selecting, physics, enabled, needsSamples, samples;
    output Real physicsOn, layerOn, requestSamples, visible;
  equation
    physicsOn = max(selecting,physics);
    layerOn = max(selecting,enabled);
    requestSamples = noEvent(if selecting>0 and needsSamples>0 and samples<=0 then 1 else 0);
    visible = noEvent(if needsSamples>0 and samples+requestSamples<=0 then 0 else physicsOn*layerOn);
  end InspectionMode;

  model DrawerTransition "A page request reveals its dock. Closing or hiding it releases the current input owner"
    input Real current, target, parentPage "One-based page indices, zero for the scene";
    input Real back, dismiss, toggleDock, toggleVisibility;
    input Real folded, hidden;
    output Real page, dockClosed, concealed;
  equation
    concealed = noEvent(if target>0 or toggleDock>0 then 0
        elseif toggleVisibility>0 then 1-hidden else hidden);
    dockClosed = noEvent(if concealed>0 then 1 elseif target>0 then 0
        elseif toggleDock>0 then 1-folded else folded);
    page = noEvent(if dockClosed>0 or dismiss>0 then 0 elseif back>0 then parentPage
        elseif target<=0 then current elseif abs(current-target)<0.5 then 0 else target);
  end DrawerTransition;

  model SwitchDisplay "Resolve remembered switches and pins independently of temporary service availability"
    input Real initialChecked, remember, initialPin;
    input Real savedChecked, savedPin "Negative when the preference is absent";
    input Real active, available, hasShortcut, hasActiveLabel, revealHeader;
    output Real checked, pinned, visiblePin, useActiveLabel, expandHeader;
  equation
    checked = noEvent(if available<=0 then 0
        elseif remember>0 and savedChecked>=0 then savedChecked else initialChecked);
    pinned = noEvent(if hasShortcut<=0 then 0 elseif savedPin>=0 then savedPin else initialPin);
    visiblePin = available*pinned;
    useActiveLabel = active*hasActiveLabel;
    expandHeader = active*revealHeader;
  end SwitchDisplay;

  model LoadProgress "Elapsed whole seconds and the determinate part of a session launch"
    input Real elapsed(unit="ms"), sessions, completed, barriers;
    output Real seconds, limit, progress;
  equation
    seconds = noEvent(floor(max(0,elapsed)/1000));
    limit = max(1,sessions)*barriers;
    progress = min(limit,max(0,completed));
  end LoadProgress;

  model KeyResponse "Digital stick travel at a host input event, independent of key repeat"
    input Real previous, held;
    input Real now(unit="ms"), stamp(unit="ms");
    output Real pressure, onPress;
  protected
    Real elapsed(unit="s"), value;
  equation
    elapsed=max(0,now-stamp)/1000;
    value=noEvent(if held>0 then min(1,previous+elapsed) else previous*.85^(elapsed/.016));
    pressure=noEvent(if value<.002 then 0 else value);
    onPress=max(.08,pressure);
  end KeyResponse;

  model ModifierGain "Fine positioning takes precedence over accelerated movement"
    input Real fast, fine;
    output Real gain;
  equation
    gain=noEvent(if fine>0 then .25 else if fast>0 then 2 else 1);
  end ModifierGain;

  model AxisCommand "Linear command in the units declared by a Control"
    input Real positive, negative, neutral, gain;
    output Real value;
  equation
    value=neutral+(positive-negative)*gain;
  end AxisCommand;

  model StickDemand "Combine digital and analog displacement in the normalized stick range"
    input Real keyPositive, keyNegative, analogPositive, analogNegative, gain;
    output Real demand;
  equation
    demand=max(-1,min(1,gain*(keyPositive-keyNegative+analogPositive-analogNegative)));
  end StickDemand;

  model SelectorStep "Forward and reverse detents, wrapping at either end"
    input Real current, count, advance, reverse;
    output Real selected;
  protected
    Real target;
  equation
    target=current+advance-reverse;
    selected=noEvent(if target<0 then count-1 else if target>=count then 0 else target);
  end SelectorStep;

  model TransmitterStick "Circular gate on pointer travel and inverse view of applied commands"
    input Real pointerX, pointerY, left, top, width, height, positiveLeft, horizontal, vertical;
    output Real commandX, commandY, thumbLeft, thumbTop;
  protected
    Real x, y, radius, orientation;
  equation
    orientation=noEvent(if positiveLeft>0 then -1 else 1);
    x=2*(pointerX-left)/max(1,width)-1;
    y=1-2*(pointerY-top)/max(1,height);
    radius=max(1,sqrt(x*x+y*y));
    commandX=orientation*x/radius;
    commandY=y/radius;
    thumbLeft=50+40*orientation*horizontal;
    thumbTop=50-40*vertical;
  end TransmitterStick;

  model ReadoutScale "Value in the display units declared on a Readout"
    input Real sampleValue, factor;
    output Real reading;
  equation
    reading=sampleValue*factor;
  end ReadoutScale;

  model Stick "Displacement and pressure of one standard gamepad axis at a sample boundary"
    input Real axis "1 and 2 are the left stick. 3 and 4 are the right stick.";
    input Real raw, prior;
    input Real elapsed(unit="s");
    input Real transmitter "Direct proportional channels for a two-stick transmitter";
    output Real demand, pressure;
  protected
    Real dead, linear, travel, filtered;
  equation
    dead = noEvent(if axis < 1.5 then 0.135 else if axis < 2.5 then 0.16 else 0.1);
    linear = noEvent(if axis < 1.5 then 0.38 else if axis < 2.5 then 0.66 else 0.32);
    travel = min(1, max(0, (abs(raw) - dead)/(1 - dead)));
    // Flight guidance already limits acceleration and jerk. Let it see the
    // current stick position, including a release or reversal, on this tick.
    demand = noEvent(sign(raw)*travel*(if transmitter>0 then 1 else linear + (1 - linear)*travel*travel));
    filtered = noEvent(if transmitter>0 then demand else demand + (prior - demand)*exp(-max(0, elapsed)/0.048));
    pressure = noEvent(if elapsed<=0 then prior elseif abs(filtered - demand) < 0.0001 then demand else filtered);
  end Stick;

  model Controller "Rearm after neutral, separate trim from camera commands and filter trigger look"
    input Real captured, blocked, pressed, deflected, trimming;
    input Real leftTrigger, rightTrigger;
    input Real priorYaw(unit="rad"), priorElevation(unit="rad"), elapsed(unit="s");
    output Real waiting, canCycle;
    output Real yaw(unit="rad"), elevation(unit="rad");
  protected
    Real turn, lift, k, targetYaw, targetElevation, nextYaw, nextElevation;
  equation
    turn = leftTrigger - rightTrigger;
    lift = min(leftTrigger, rightTrigger);
    waiting = noEvent(if captured > 0 or (blocked > 0 and (pressed > 0 or
        deflected > 0 or max(leftTrigger, rightTrigger) > 0.04)) then 1 else 0);
    canCycle = noEvent(if waiting > 0 or trimming > 0 then 0 else 1);
    k = exp(-12*min(0.08, max(0, elapsed)));
    targetYaw = noEvent(sign(turn)*max(0, abs(turn) - 0.04)*1.88/0.96);
    targetElevation = max(0, lift - 0.04)*1.5707963267948966/0.96;
    nextYaw = targetYaw + (priorYaw - targetYaw)*k;
    nextElevation = targetElevation + (priorElevation - targetElevation)*k;
    yaw = noEvent(if waiting > 0 then 0 else if abs(nextYaw - targetYaw) < 0.0002 then targetYaw else nextYaw);
    elevation = noEvent(if waiting > 0 then 0 else if abs(nextElevation - targetElevation) < 0.0002 then targetElevation else nextElevation);
  end Controller;

  model Bearing "Clockwise heading of the body X axis in the east, up, south scene frame"
    input Real x, y, z, w "Body orientation expressed in the scene frame";
    output Real heading(unit="deg"), degrees, sector, available;
  protected
    Real east, north, angle, rounded, octant;
  equation
    east = 1 - 2*(y*y + z*z);
    north = 2*(w*y - x*z);
    available = noEvent(if east*east + north*north > 1e-12 then 1 else 0);
    angle = noEvent(if available > 0 then atan2(east,north)*57.29577951308232 else 0);
    heading = noEvent(angle - 360*floor(angle/360));
    rounded = noEvent(floor(heading + 0.5));
    degrees = noEvent(rounded - 360*floor(rounded/360));
    octant = noEvent(floor(heading/45 + 0.5));
    sector = noEvent(octant - 8*floor(octant/8));
  end Bearing;
  model FormValue "Apply the displayed range before converting to model units"
    input Real raw, minimum, maximum, scale, offset;
    output Real value;
  equation
    value = max(minimum, noEvent(if maximum > 0 then min(maximum,raw) else raw))*scale + offset;
  end FormValue;

  model WindSetting "Speed and meteorological source bearing can be edited independently"
    input Real east(unit="m/s"), north(unit="m/s"), speed(unit="m/s"), direction(unit="deg");
    input Real changeSpeed, changeDirection;
    output Real windEast(unit="m/s"), windNorth(unit="m/s");
  protected
    Real siteSpeed(unit="m/s"), magnitude(unit="m/s"), angle(unit="rad"), bearing(unit="rad");
    Real u(unit="m/s"), v(unit="m/s");
  equation
    siteSpeed = sqrt(east*east + north*north);
    magnitude = noEvent(if changeSpeed > 0 then speed else siteSpeed);
    bearing = atan2(-east,noEvent(if siteSpeed > 0 then -north else 1));
    angle = noEvent(if changeDirection > 0 then direction*0.017453292519943295 else bearing);
    u = -magnitude*sin(angle);
    v = -magnitude*cos(angle);
    windEast = noEvent(if changeSpeed <= 0 and changeDirection <= 0 then east else u);
    windNorth = noEvent(if changeSpeed <= 0 and changeDirection <= 0 then north else v);
  end WindSetting;

  model OverrideTime "Schedule weather overrides on the next centisecond, including the current tick"
    input Real elapsed(unit="s"), delaySeconds(unit="s");
    output Real due(unit="s"), accepted;
  equation
    accepted = noEvent(if delaySeconds>=0 then 1 else 0);
    due = noEvent(-floor(-(elapsed + delaySeconds - 1e-9)*100)/100);
  end OverrideTime;

  model ForecastMode "Forecast source, clock ownership and scheduled edits independently of browser timers"
    input Real live, pinned, hasOrigin, clockSet, chosenUtc;
    input Real editCount, clears, changes;
    input Real elapsed(unit="s"), lastDue(unit="s");
    output Real fetch, showFile, manual, syncClock, pollMs(unit="ms"), controlled, hasClock;
  protected
    constant Real refresh(unit="s")=900;
    Real edited;
  equation
    fetch = live*hasOrigin;
    showFile = pinned;
    manual = noEvent(if showFile+fetch>0 then 0 else 1);
    syncClock = noEvent(if fetch>0 and chosenUtc<=0 then 1 else 0);
    pollMs = fetch*refresh*1000;
    edited = noEvent(if editCount<=0 or (clears>0 and changes<=0 and lastDue<=elapsed) then 0 else 1);
    controlled = noEvent(if manual>0 then edited else 1);
    hasClock = max(fetch,clockSet);
  end ForecastMode;

  model CloudTravel "Advect only over elapsed simulation time and restart on rewind"
    input Real seconds(unit="s"), previous(unit="s");
    input Real priorEast(unit="m"), priorNorth(unit="m"), east(unit="m/s"), north(unit="m/s"), storm;
    output Real driftEast(unit="m"), driftNorth(unit="m"), strikeBearing(unit="rad"), flash, stormy;
  protected
    Real dt(unit="s"),pulse,peak,burst;
  equation
    dt=seconds-previous;
    driftEast=noEvent(if dt<0 then 0 else priorEast+east*dt);
    driftNorth=noEvent(if dt<0 then 0 else priorNorth+north*dt);
    strikeBearing=noEvent(3*sin(floor(seconds/14)*31.2));
    pulse=max(0,cos(seconds*0.45));
    peak=pulse^5;
    burst=peak^8;
    flash=storm*burst^8*(1+sin(seconds*59)*0.6);
    stormy=noEvent(if storm>0.3 then 1 else 0);
  end CloudTravel;

  model SkyStyle "Twilight backdrop, lamp hue, navigation lights and haze from the selected sky"
    input Real sunUp,warm,visibility(unit="m");
    output Real daylight,skyRed,skyGreen,skyBlue,lampRed,lampGreen,lampBlue;
    output Real keyColor,padIntensity,fogGain,fogNear(unit="m"),fogFar(unit="m");
  protected
    Real dusk,night,day,fade,air;
  equation
    daylight=min(1,max(0,(sunUp+0.12)/0.5));
    dusk=max(0,1-abs(sunUp-0.1)*3.2);
    night=(1-daylight)*(1-dusk);
    day=daylight*(1-dusk);
    skyRed=night*0.055+day*158/255+dusk*252/255;
    skyGreen=night*0.115+day*196/255+dusk*164/255;
    skyBlue=night*0.2+day*222/255+dusk*113/255;
    lampRed=night*0.6+day+dusk;
    lampGreen=night*0.76+day+dusk*0.66;
    lampBlue=night+day+dusk*0.39;
    keyColor=noEvent(if warm>0.5 then 16756598 else 16770740) "sRGB amber or daylight";
    fade=min(1,max(0,(sunUp+0.02)/0.12));
    padIntensity=0.65*(1-fade*fade*(3-2*fade));
    air=min(1,max(0,(sunUp+0.12)/0.3));
    fogGain=0.012+air*air*(3-2*air);
    fogNear=min(1200,visibility*0.025);
    fogFar=max(2,min(23000,visibility*0.62));
  end SkyStyle;

  model DrawingScale "Limit the physical pixel ratio independently of overlay text"
    input Real ratio,limit,scale;
    output Real pixels;
  equation
    pixels=min(ratio,limit)*scale;
  end DrawingScale;

  model RayBuffer "Fit a uniformly scaled view inside the adapter's texture limit"
    input Real width,height,deviceRatio,preset,limit;
    output Real columns,rows;
  protected
    Real scale;
  equation
    scale=min(preset*deviceRatio,limit/max(1,max(width,height)));
    columns=max(1,noEvent(floor(.5+width*scale)));
    rows=max(1,noEvent(floor(.5+height*scale)));
  end RayBuffer;

  model DrawerInset "A wide open drawer reserves the bottom of the camera, a narrow one the left"
    input Real visible, viewportWidth, panelWidth, horizontalOverlap, verticalOverlap;
    output Real left, bottom;
  equation
    left = noEvent(if visible > 0 and panelWidth <= viewportWidth*0.65 then max(0,horizontalOverlap) else 0);
    bottom = noEvent(if visible > 0 and panelWidth > viewportWidth*0.65 then max(0,verticalOverlap) else 0);
  end DrawerInset;
  annotation(Documentation(info="<html>
<p>These equations map session state to display choices.
<a href=\"modelica://Rumoca.GUI.Session.ControlFace\">ControlFace</a> converts slider
precision to an increment.
<a href=\"modelica://Rumoca.GUI.Session.SceneSurface\">SceneSurface</a> chooses a water
reference height or a visible grid.</p>
</html>"));
end Session;
