// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Sailing;
package RaceControl "Steward observations and course controls for a networked sailing race"

  model RaceStart "Allow five minutes after the host publishes a course or restarts a heat"
    input Real utc(unit="s");
    output Real startUTC(unit="s");
  equation
    startUTC=noEvent(floor(utc)+300);
  end RaceStart;

  model RaceObserver "Review fleet or catamaran contacts in the wind-from frame"
    input Real fleet, catamaran, bearing;
    output Real active, windFrom;
  equation
    active=noEvent(if max(fleet,catamaran)>0 then 1 else 0);
    windFrom=bearing+3.141592653589793;
  end RaceObserver;

  model RacePeer "Only active racing hulls participate in two-boat obligations"
    input Real presence, kind;
    output Real active, catamaran;
  equation
    active=noEvent(if presence>0.5 and kind<2 then 1 else 0);
    catamaran=noEvent(if abs(kind-1)<=0 then 1 else 0);
  end RacePeer;

  model RaceMarkForce "Use the magnitude of the transmitted force, excluding moments"
    input Real x(unit="N"), y(unit="N"), z(unit="N");
    output Real load(unit="N");
  equation
    load=sqrt(x*x+y*y+z*z);
  end RaceMarkForce;

  model RaceHeat "Keep the crossing sample and retain unresolved calls across rolling starts"
    input Real stage, previousStage, countdown(unit="s"), stamp(unit="s"), priorStamp(unit="s");
    output Real racing, restart, historyStart(unit="s"), interval(unit="s");
  equation
    racing=noEvent(if (stage>0 and stage<5) or (abs(stage)<=0 and countdown<=240)
      or (abs(previousStage-4)<=0 and abs(stage-5)<=0) then 1 else 0);
    restart=noEvent(if abs(stage)<=0 and previousStage>0 then 1 else 0);
    historyStart=stamp-0.75;
    interval=stamp-priorStamp;
  end RaceHeat;

  model RaceTack "Hold the last side through head to wind and use sheet side dead downwind"
    input Real windFrom, heading, sheet, previousOff, previousTurning, previousSide;
    output Real off, turning, side;
  protected
    Real bearing, crossed, sheetSide;
  equation
    bearing=windFrom-heading;
    off=atan2(sin(bearing),cos(bearing));
    crossed=noEvent(if previousOff*off<0 and abs(previousOff)<0.50 and abs(off)<0.50 then 1 else 0);
    turning=noEvent(if max(crossed,previousTurning)>0 and abs(off)<0.76 then 1 else 0);
    sheetSide=noEvent(if sheet>0 then 1 elseif sheet<0 then -1 else 0);
    side=noEvent(if abs(sin(off))>0.045 then (if off>0 then 1 else -1)
      elseif cos(off)<0 then sheetSide else previousSide);
  end RaceTack;

  model HullSize "Contact envelope of the observed racing class"
    input Real catamaran;
    output Real length(unit="m");
  equation
    length=noEvent(if catamaran>0 then 5.11 else 2.43);
  end HullSize;

  model RaceClaim "One boat's obligation and the course change immediately before contact"
    input Real east, north, heading, side, turning, catamaran;
    input Real peerEast, peerNorth, peerHeading, peerSide, peerTurning, peerCatamaran;
    input Real windFrom, observed, lastHeading, lastEast, lastNorth, lastPeerEast, lastPeerNorth;
    output Real rule, closedRoom;
  protected
    HullSize own, peer;
    Real dx, dy, alignment, ahead, behind, windward, sameTack;
    Real change, target, priorAngle, currentAngle, lastGap;
  equation
    own.catamaran=catamaran;
    peer.catamaran=peerCatamaran;
    dx=peerEast-east;
    dy=peerNorth-north;
    alignment=abs(cos(heading-peerHeading));
    ahead=dx*cos(heading)+dy*sin(heading);
    behind=-dx*cos(peerHeading)-dy*sin(peerHeading);
    windward=-dx*cos(windFrom)-dy*sin(windFrom);
    sameTack=noEvent(if ahead>(peer.length+own.length*alignment)/2 then 12
      elseif behind>(own.length+peer.length*alignment)/2 then 0
      elseif windward>0.12 then 11 else 0);
    rule=noEvent(if turning>0 then (if peerTurning<=0 or abs(sameTack-12)<0.5 then 13 else 0)
      elseif peerTurning>0 or abs(side)<0.5 or abs(peerSide)<0.5 then 0
      elseif abs(side-peerSide)>0.5 then (if side>0 then 10 else 0) else sameTack);
    target=atan2(dy,dx);
    change=abs(atan2(sin(heading-lastHeading),cos(heading-lastHeading)));
    priorAngle=abs(atan2(sin(target-lastHeading),cos(target-lastHeading)));
    currentAngle=abs(atan2(sin(target-heading),cos(target-heading)));
    lastGap=sqrt((lastEast-lastPeerEast)^2+(lastNorth-lastPeerNorth)^2);
    closedRoom=noEvent(if observed>0 and change>=0.19 and priorAngle-currentAngle>0.16
      and lastGap<(own.length+peer.length)*0.70 then 1 else 0);
  end RaceClaim;

  model RaceCall "Call a single clear obligation unless the stand-on boat closed the gap"
    input Real ownRule, peerRule, ownTurn, peerTurn;
    output Real rule;
  equation
    rule=noEvent(if ownRule>0 and peerRule<=0 and peerTurn<=0 then ownRule
      elseif peerRule>0 and ownRule<=0 and ownTurn>0 then 16 else 0);
  end RaceCall;

  model RaceContact "Rearm after separation and omit uncertain mark-room calls"
    input Real racing, east, north, catamaran, side, off;
    input Real peerEast, peerNorth, peerCatamaran, peerSide, peerOff, force, priorContact;
    output Real clear, touching, review, checkRoom;
  protected
    HullSize own, peer;
    Real gap, loaded, crossing;
  equation
    own.catamaran=catamaran;
    peer.catamaran=peerCatamaran;
    gap=sqrt((east-peerEast)^2+(north-peerNorth)^2);
    clear=noEvent(if gap>own.length+0.5*peer.length then 1 else 0);
    loaded=noEvent(if force>10 then 1 else 0);
    touching=noEvent(if gap<0.5*(own.length+peer.length)+0.5 then max(loaded,priorContact) else loaded);
    review=noEvent(if racing>0 and priorContact<=0 then loaded else 0);
    crossing=noEvent(if abs(side-peerSide)>0.5 and cos(off)>0.7 and cos(peerOff)>0.7 then 1 else 0);
    checkRoom=review*(1-crossing);
  end RaceContact;

  model RaceMark "Zone entry, available room and the leading edge of a mark touch"
    input Real east, north, catamaran, markEast, markNorth, force, index;
    input Real racing, priorContact, called;
    output Real zone, clear, touching, rule;
  protected
    HullSize own;
    Real gap, loaded;
  equation
    own.catamaran=catamaran;
    gap=sqrt((east-markEast)^2+(north-markNorth)^2);
    zone=noEvent(if index>0 and gap<3*own.length then 1 else 0);
    clear=noEvent(if gap<own.length then 0 else 1);
    loaded=noEvent(if force>1 then 1 else 0);
    touching=noEvent(if clear>0 then loaded else max(loaded,priorContact));
    rule=noEvent(if racing>0 and loaded>0 and priorContact<=0 and called<=0 then 31 else 0);
  end RaceMark;

  model RacePenalty "RRS 44.1 charges one turn for touching a mark and two for a Part 2 incident"
    input Real rule;
    output Real turns;
  equation
    turns=noEvent(if abs(rule-31)<0.5 then 1 else 2);
  end RacePenalty;

  model RaceTurn "Count a continuous moving turn and enforce the same direction for a second turn"
    input Real interval, clear, newCall, speed, heading, east, north, lastHeading, lastEast, lastNorth;
    input Real rotation, distance, direction, turned, turns, windFrom;
    output Real nextRotation, nextDistance, nextDirection, nextTurned, done, side, degrees;
  protected
    constant Real fullTurn=6.283185307179586;
    Real delta, gap, moving, angle, path, complete, way, credit;
  equation
    delta=atan2(sin(heading-lastHeading),cos(heading-lastHeading));
    gap=sqrt((lastEast-east)^2+(lastNorth-north)^2);
    moving=noEvent(if turns>0 and newCall<=0 and clear>0 and abs(speed)>=0.30 and
      interval>0 and interval<0.8 and abs(delta)<0.65 then 1 else 0);
    angle=moving*(rotation+delta);
    path=moving*(distance+gap);
    complete=noEvent(if abs(angle)>=fullTurn-0.05 and path>1 then 1 else 0);
    way=noEvent(if angle<0 then -1 else 1);
    credit=noEvent(if abs(direction)<0.5 or abs(direction-way)<0.5 then complete else 0);
    nextRotation=noEvent(if complete>0 or moving<=0 then 0 else angle);
    nextDistance=noEvent(if complete>0 then 0 else path);
    nextDirection=noEvent(if credit>0 then way else direction);
    nextTurned=turned+credit;
    done=noEvent(if credit>0 and nextTurned>=turns then 1 else 0);
    side=noEvent(if sin(windFrom-heading)<0 then -1 else 1);
    degrees=noEvent(floor(abs(nextRotation)*360/fullTurn+0.5));
  end RaceTurn;

  model RaceProgress "Keep a visible final increment until the turn has been accepted"
    input Real remaining, degrees;
    output Real allowed, displayed;
  equation
    allowed=noEvent(if remaining>0 then 0 else 1);
    displayed=noEvent(min(350,floor(degrees/10)*10));
  end RaceProgress;

  model RaceGate "Coordinate limits and minimum gate span in local east and north metres"
    input Real east, north, otherEast, otherNorth;
    output Real inBounds, separated;
  equation
    inBounds=noEvent(if max(abs(east),abs(north))<=2000 then 1 else 0);
    separated=noEvent(if (east-otherEast)^2+(north-otherNorth)^2>=4 then 1 else 0);
  end RaceGate;

  model RaceLeg "Translate chart indices to the course scorer's one-based buoy and committee slots"
    input Real first, second, gate, port, capacity;
    output Real kind, firstSlot, secondSlot;
  equation
    kind=noEvent(if gate>0 then 2 elseif port>0 then 1 else -1);
    firstSlot=noEvent(if abs(first-1)<0.5 then capacity+1 else max(1,first));
    secondSlot=noEvent(if gate<=0 then 1 elseif abs(second-1)<0.5 then capacity+1 else max(1,second));
  end RaceLeg;

  model RacerLaunch "Stage the fleet astern of the start line and stagger the approaching hulls"
    input Real pinEast, pinNorth, committeeEast, committeeNorth, prevailing, customCourse;
    input Real assigned, laneIndex, fallbackLane, startUTC, utc;
    output Real lane(unit="m"), heading(unit="rad"), east(unit="m"), north(unit="m");
    output Real speed(unit="m/s");
  protected
    Real normal, upwind, remaining, approach;
  equation
    normal=atan2(committeeEast-pinEast,pinNorth-committeeNorth);
    upwind=noEvent(if customCourse>0 then normal else prevailing+3.141592653589793);
    lane=noEvent(if assigned>0 then -26+13*laneIndex else fallbackLane);
    remaining=startUTC-utc;
    approach=noEvent(if remaining>40 then 42 else min(32,max(9,remaining*2)));
    heading=upwind+1.04;
    east=(pinEast+committeeEast)/2-sin(upwind)*lane-approach*cos(heading);
    north=(pinNorth+committeeNorth)/2+cos(upwind)*lane-approach*sin(heading);
    speed=2.1;
  end RacerLaunch;

  model RacerValue "Quantize one channel on the sender's wire grid"
    input Real raw;
    output Real value;
  equation
    value=noEvent(floor(raw*1e5+0.5)/1e5);
  end RacerValue;

  model RacerBlend "Blend one continuously sampled channel"
    input Real first, second, blend;
    output Real value;
  equation
    value=first+blend*(second-first);
  end RacerBlend;

  model RacerPose "Predict the hull from its latest horizontal velocity and unwrap the yaw"
    input Real x, y, previousYaw, yaw, vx, vy, yawRate, blend, lead;
    output Real east, north, heading;
  protected
    Real turn;
  equation
    turn=atan2(sin(yaw-previousYaw),cos(yaw-previousYaw));
    east=x+lead*vx;
    north=y+lead*vy;
    heading=previousYaw+blend*turn+lead*yawRate;
  end RacerPose;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.Marine.Sailing.RaceControl.RaceStart\">RaceStart</a> rounds
the publication time down to whole seconds before adding 300 s.
<a href=\"modelica://Rumoca.Marine.Sailing.RaceControl.RaceGate\">RaceGate</a> checks
whether the first point lies within ±2000 m on both local axes and whether the two
points are at least 2 m apart.</p>
<p>Use <a href=\"modelica://Rumoca.Marine.Sailing.RaceControl.RaceLeg\">RaceLeg</a> to
convert chart indices to the scorer's one-based slots. The scoring rules here describe
the simulated race.</p>
</html>"));
end RaceControl;
