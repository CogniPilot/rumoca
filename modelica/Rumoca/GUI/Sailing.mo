// SPDX-License-Identifier: Apache-2.0
within Rumoca.GUI;
package Sailing "Bow-up instruments and sea observations for the Ocean race"
  record Panel "Face artwork, speech, clock and sea state legends"
    parameter String background="#112a34", bow="#fff", boat="#f0f8f6", warning="#ffb6a4";
    parameter String danger="rgba(242,104,81,.28)", limit="#f28c74", wind="#ffd091", muted="#c9dfe1";
    parameter String major="#d2e4e8", minor="#77949c", north="#ffc46e", ink="#e2eff0", water="#71dce4";
    parameter String outline="#172831", mark="#ffade3", clockInk="#a5e5e0";
    parameter String normalFont="bold 10px monospace", miniFont="bold 19px monospace";
    parameter String speedFont="bold 13px system-ui", textFont="bold 12px system-ui", smallFont="11px system-ui";
    parameter String hull="M0 -21 Q11 -7 7 15 L-7 15 Q-11 -7 0 -21";
    parameter String indexPath="M0 -37 L-4 -46 L4 -46 Z", targetPath="M0 -31 L4 -21 L0 -23 L-4 -21 Z";
    parameter String cardinal1="N", cardinal2="E", cardinal3="S", cardinal4="W";
    parameter String direction0="Calm", direction1="Bow", direction2="Aft", direction3="{angle}° P", direction4="{angle}° S";
    parameter String from0="", from1=" from the bow", from2=" from astern";
    parameter String from3=" from {angle} degrees port", from4=" from {angle} degrees starboard";
    parameter String trueWind="True wind", estimate="Est. true wind", apparentWind="Apparent wind", pending="Wind estimate pending";
    parameter String boatSpeed="Boat speed", groundSpeed="Ground speed", speed="Speed", knots="{speed} kn";
    parameter String heading="Heading {bearing} true. ", overGround="Speed over ground {speed}. ";
    parameter String current="Current to {bearing}  {speed} m/s", waypoint="{label}  {bearing}  {range} m";
    parameter String reached=" {label} bearing {bearing}, {range} metres.";
    parameter String exclusion=" Heading inside the no-go sector.", clear=" Heading clear of the no-go sector.";
    parameter String phase0="", phase1="Return behind line", phase2="Current heat {time}";
    parameter String phase3="Start open · Race {time}", phase4="Over early · Race {time}";
    parameter String phase5="Leg {leg}/3 · Race {time}", phase6="Finished · {time}";
    parameter String next0="Starts in {time}", next1="Next start {time}", compact0="In {time}", compact1="Next {time}";
    parameter String start="START", startNow="Start", startIn="Start in {time}", race="Race panel";
    parameter String cue0="Wait for start", cue1="Cross upwind", cue2="Mark 1", cue3="Mark 2", cue4="Cross finish downwind", cue5="Finished";
    parameter String cue6="Waiting for controlled position", cue7="Over early · Return behind the start line";
    parameter String lap="Lap {time}", lastLap="Last lap {time}", waiting="Waiting for racer position";
    parameter String glassy="Calm (glassy)", rippled="Calm (rippled)", smooth="Smooth", slight="Slight";
    parameter String moderate="Moderate", rough="Rough", veryRough="Very rough", high="High", veryHigh="Very high", extreme="Phenomenal";
    parameter String report="Sea state {code} · {name} · Hm0 ≈ {height} m";
    parameter String swell="Swell · {height} m crest to trough · {length} m wavelength", noSwell="No regular swell";
  end Panel;

  model FinishRoster "Public lap board labels and allowlist of names from older rooms"
    constant String names[32]={
      "Alma","Amir","Avery","Beatrice","Caleb","Cameron","Dalia","Diego",
      "Emery","Fatima","Felix","Harper","Hugo","Imani","Isabel","Jamie",
      "Jules","Kai","Leila","Leo","Linh","Maya","Morgan","Nico",
      "Noor","Oliver","Priya","Quinn","Rafael","Robin","Sofia","Theo"};
    constant Integer nameLength=40, policyLength=96, places=10, heats=8, requestMs=1000;
    constant String bestFeeding="Best 5 min feeding", lapTime="Lap time", room="Room ", localDevice="This device";
    constant String noFeeding="No feeding scores yet.", noLaps="No finished laps yet.", caught=" caught";
    constant String confirmClear="Clear all lap times and feeding scores for this room?";
    constant String player="Player", localUser="You", defaultPilot="vmg";
    constant String feeding[3]={"shark","manta","whale"};
    constant String controllers[4,2]={{"vmg","VMG autopilot"},{"rl","RL policy"},
      {"nmpc","Scenario NMPC"},{"mppi","MPPI"}};
  end FinishRoster;

  model FinishTime "One timestamp per heat with a communication grace interval"
    input Real heat, finish, proposal, nowSeconds, delay;
    output Real eligible, settled;
  equation
    eligible=noEvent(if finish>heat and finish-heat<3600 then 1 else 0);
    settled=noEvent(if nowSeconds-proposal>=delay then 1 else 0);
  end FinishTime;

  model LapTime "Elapsed time rounded to the nearest tenth"
    input Real seconds;
    output Real tenths, minutes, remainder;
  equation
    tenths=noEvent(floor(seconds*10+.5));
    minutes=noEvent(floor(tenths/600));
    remainder=(tenths-600*minutes)/10;
  end LapTime;

  model RaceObservation "Keep gate crossings on a continuous seat trajectory and bound the race clock step"
    input Real sameSeat, prior, clockSeconds, previousClock, traceSeconds, previousTrace;
    input Real east, north, priorEast, priorNorth;
    output Real restart, advance, retryAt;
  protected
    Real dt, travel, limit;
  equation
    dt=clockSeconds-previousClock;
    travel=sqrt((east-priorEast)^2+(north-priorNorth)^2);
    limit=12+80*min(dt,.5);
    restart=noEvent(if sameSeat<=0 or (prior>0 and
        (dt<0 or traceSeconds<previousTrace or travel>limit)) then 1 else 0);
    advance=noEvent(if restart<=0 and dt>=.049 then min(dt,.1) else 0);
    retryAt=clockSeconds+5;
  end RaceObservation;

  model FeedingObservation "Difference the habitat's running total only within the same continuous session"
    input Real prior, clockSeconds, previousClock, total, previousTotal;
    output Real restart, caught, expireAt;
  equation
    restart=noEvent(if prior>0 and (clockSeconds<previousClock or total<previousTotal) then 1 else 0);
    caught=noEvent(if prior>0 and restart<=0 then total-previousTotal else 0);
    expireAt=clockSeconds-300;
  end FeedingObservation;

  model SeaScale "Inclusive upper limits in metres for the WMO sea state codes"
    output Real glassy, rippled, smooth, slight, moderate, rough, veryRough, high, veryHigh;
  equation
    glassy=0;
    rippled=.1;
    smooth=.5;
    slight=1.25;
    moderate=2.5;
    rough=4;
    veryRough=6;
    high=9;
    veryHigh=14;
  end SeaScale;

  model SeaCode "The exact boundary belongs to the lower class"
    input Real height(unit="m");
    output Real code;
  protected
    SeaScale limit;
  equation
    code=noEvent(if height<0 then -1 elseif height<=limit.glassy then 0
      elseif height<=limit.rippled then 1 elseif height<=limit.smooth then 2
      elseif height<=limit.slight then 3 elseif height<=limit.moderate then 4
      elseif height<=limit.rough then 5 elseif height<=limit.veryRough then 6
      elseif height<=limit.high then 7 elseif height<=limit.veryHigh then 8 else 9);
  end SeaCode;

  model SeaSample "Accumulate the first two moments of the incident wave tile"
    input Real level, total, squares;
    output Real nextTotal, nextSquares;
  equation
    nextTotal = total+level;
    nextSquares = squares+level*level;
  end SeaSample;

  model SeaHeight "Exclude the mean tide and add the independent sinusoidal swell variance"
    input Real samples, total, squares, amplitude, waveEast, waveNorth;
    output Real height, hasSwell, crestToTrough, wavelength;
  protected
    Real waveNumber, variance;
  equation
    variance = max(0,squares/max(1,samples)-(total/max(1,samples))^2);
    height = 4*sqrt(variance+amplitude^2/2);
    waveNumber = sqrt(waveEast^2+waveNorth^2);
    hasSwell = noEvent(if abs(amplitude)>0 and waveNumber>0 then 1 else 0);
    crestToTrough = 2*amplitude;
    wavelength = noEvent(if waveNumber>0 then 2*atan2(0,-1)/waveNumber else 0);
  end SeaHeight;

  model RaceClock "Count down to the start and count up on the active leg or heat"
    input Real stage, remaining, elapsed, heatAge, early, roomHeat;
    output Real minutes, seconds, nextMinutes, nextSeconds, phase, leg, racing;
  protected
    Real countdown, duration, age;
  equation
    countdown = max(0,noEvent(-floor(-remaining)));
    duration = noEvent(if stage>=2 then elapsed else heatAge);
    age = max(0,noEvent(floor(duration)));
    minutes = noEvent(floor(age/60));
    seconds = age-60*minutes;
    nextMinutes = noEvent(floor(countdown/60));
    nextSeconds = countdown-60*nextMinutes;
    leg = stage-1;
    phase = noEvent(if stage>=5 then 6 elseif stage>=2 then 5 elseif stage>=1 then 3+early
        elseif roomHeat>0 and heatAge>=0 then 2 else early);
    racing = noEvent(if phase>=2 then 1 else 0);
  end RaceClock;

  model RaceStart "Detect a countdown wrap, identify the heat and choose the course instruction"
    input Real stage, remaining, previous, hasPrevious, lapTime, utc, heat, hasHeat, start, nextStart;
    input Real connected, scored, early, drone;
    output Real left, horn, starting, tenths, heatAge, roomHeat, cue, showMark, onCourse;
  protected
    constant Real period=300;
  equation
    left = noEvent(-floor(-remaining));
    horn = noEvent(if hasPrevious>0 and previous<5 and left>period-5 then 1 else 0);
    starting = noEvent(if left>period-2 and stage>0 then 1 else 0);
    tenths = noEvent(floor(lapTime*10+.5));
    heatAge = utc - noEvent(if hasHeat>0 then heat else max(start,nextStart-period));
    roomHeat = noEvent(if connected>0 or start>0 then 1 else 0);
    cue = noEvent(if scored<=0 then 6 elseif early>0 then 7 else stage);
    showMark = noEvent(if drone>0 or (stage>=2 and stage<=3) then 1 else 0);
    onCourse = noEvent(if stage>=2 then 1 else 0);
  end RaceStart;

  model CourseTrack "Only a new timestamp from the same racer supplies an interval"
    input Real same, valid, prior, previousTime, currentTime;
    output Real reset, writeSample, measure, interval;
  equation
    interval=currentTime-previousTime;
    reset=noEvent(if same<=0 or valid<=0 or prior<=0 or interval<0 then 1 else 0);
    writeSample=noEvent(if reset>0 or interval>0 then valid else 0);
    measure=writeSample*(1-reset);
  end CourseTrack;

  model DialWind "From angle in bow coordinates and the corresponding spoken direction"
    input Real speed, angle;
    output Real present, directional, knots, degrees, direction;
  equation
    present=noEvent(if speed>=0 then 1 else 0);
    directional=noEvent(if speed>.01 then 1 else 0);
    knots=speed*1.94384449;
    degrees=noEvent(floor(abs(angle)*180/atan2(0,-1)+.5));
    direction=noEvent(if directional<=0 then 0 elseif degrees<=0 then 1
      elseif abs(degrees-180)<.5 then 2 elseif angle<0 then 3 else 4);
  end DialWind;

  model DialCourse "Suppress a coincident waypoint and choose the relevant velocity label"
    input Real distance, speed, animal, vessel;
    output Real hasWaypoint, metres, knots, label;
  protected
    DialWind boat(speed=speed,angle=0);
  equation
    hasWaypoint=noEvent(if distance>=.01 then 1 else 0);
    metres=noEvent(floor(distance+.5));
    knots=boat.knots;
    label=noEvent(if animal>0 then 0 elseif vessel>0 then 1 else 2);
  end DialCourse;

  model DialFace "Geometry of the full and miniature compass in logical canvas units"
    input Real heading, sector, selectedFrom, noGo, targetAngle, small, canvasWidth;
    output Real radius, rotation, markRotation, fullCircle, centerX, centerY, width, height, scale, pixelHeight;
    output Real sectorRotation, pointerRotation, limitWidth, arcWidth, limitX, limitY, edgeX, edgeY;
    output Real arrowTip, arrowTail, arrowWidth, outlineWidth, markCount;
  protected
    Real quarter, weight;
  equation
    radius=39;
    quarter=atan2(1,0);
    fullCircle=4*quarter;
    weight=1+small;
    rotation=quarter-heading;
    markRotation=heading-targetAngle;
    centerX=noEvent(if small>0 then 50 else 51);
    centerY=noEvent(if small>0 then 53 else 48);
    width=noEvent(if small>0 then 100 else 274);
    height=noEvent(if small>0 then 100 else 132);
    scale=noEvent(if small>0 then canvasWidth/width else 2);
    pixelHeight=192;
    sectorRotation=sector-quarter;
    pointerRotation=selectedFrom-quarter;
    limitWidth=1.5*weight;
    arcWidth=3;
    limitX=11*cos(noGo);
    limitY=11*sin(noGo);
    edgeX=radius*cos(noGo);
    edgeY=radius*sin(noGo);
    arrowTip=radius-14*weight;
    arrowTail=radius+3;
    arrowWidth=4*weight;
    outlineWidth=2;
    markCount=36;
  end DialFace;

  model DialMark "Ten-degree ticks and upright labels on the rotating true card"
    input Real tick, radius, rotation, small, detailed;
    output Real degrees, major, visible, cardinal, letter, stroke;
    output Real x0, y0, x1, y1, textX, textY;
  protected
    Real depth, at;
    Rumoca.GUI.Instruments.RosePoint point(x=0,y=0,bearing=degrees,radius=1,rotation=rotation);
  equation
    degrees=tick*10;
    major=noEvent(if tick-3*floor(tick/3)<.5 then 1 else 0);
    visible=noEvent(if small>0 then major else 1);
    cardinal=noEvent(if tick-9*floor(tick/9)<.5 then 1+tick/9 else 0);
    letter=noEvent(if small>0 then (if tick<.5 then 1 else 0) elseif cardinal>0 then 1 else major*detailed);
    stroke=(1+.5*major)*(1+small);
    depth=3+4*major;
    at=radius-15-3*small;
    x0=(radius-1)*point.px;
    y0=(radius-1)*point.py;
    x1=(radius-depth)*point.px;
    y1=(radius-depth)*point.py;
    textX=at*point.px;
    textY=at*point.py;
  end DialMark;

  model DialRows "Wind, current, target and race clock rows"
    input Real detailed, apparent, hasWind, drone, hasPhase, currentSpeed, currentBearing;
    output Real x, right, speedY, trueY, apparentY, windX, pendingY, currentY, targetY, phaseY, nextY;
    output Real showTrue, showApparent, pending, hasCurrent, showBearing;
  equation
    x=98;
    right=271;
    speedY=14;
    trueY=noEvent(if detailed>0 then 28 else 32);
    apparentY=noEvent(if detailed>0 then 42 else 32);
    windX=noEvent(if detailed>0 then 226 else 266);
    pendingY=32;
    currentY=45;
    targetY=61;
    phaseY=77;
    nextY=noEvent(if hasPhase>0 then 92 else 80);
    showTrue=max(detailed,1-apparent);
    showApparent=max(detailed,apparent);
    pending=drone*(1-hasWind);
    hasCurrent=noEvent(if currentSpeed>=0 then 1 else 0);
    showBearing=noEvent(if currentBearing>=0 then 1 else 0);
  end DialRows;
  annotation(Documentation(info="<html>
<p>The instrument panel keeps the bow at the top. Read port and starboard directions relative
to that orientation. The panel labels boat speed in knots and the current in m/s. Use
<a href=\"modelica://Rumoca.GUI.Chart\">Chart</a> for a north-up view.</p>
</html>"));
end Sailing;
