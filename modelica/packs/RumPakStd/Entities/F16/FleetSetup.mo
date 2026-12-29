// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.F16;
package FleetSetup "Seat assignments and visual sources for one local formation"

  model FleetPlan "Practice flights do not end when a team has no aircraft"
    input Real count, capacity, groups, armed;
    output Real valid, contested;
  equation
    valid=noEvent(if count>=1 and count<=capacity then 1 else 0);
    contested=noEvent(if armed>0 and abs(groups-2)<0.5 then valid else 0);
  end FleetPlan;

  model FleetTeam "Map each team identifier to its callsign group, or reject it"
    input Real team;
    output Real side "0 blue, 1 red, -1 unknown";
  equation
    side=noEvent(if abs(team-1)<=0 then 0 elseif abs(team-2)<=0 then 1 else -1);
  end FleetTeam;

  model FleetSeat "Only the lead may be manual. Its physics setting belongs to the session"
    input Real seat, team, blueBefore, handFlown, controllerKnown, spawnKnown, occupied;
    input Real hasOverride, wellFormed;
    output Real valid, duplicate, manual, side, number, nextBlue;
  protected
    FleetTeam member;
    Real pilotKnown, blue;
  equation
    member.team=team;
    manual=noEvent(if handFlown>0 and seat<0.5 then 1 else 0);
    pilotKnown=noEvent(if handFlown>0 then manual else controllerKnown);
    valid=noEvent(if wellFormed>0 and member.side>=0 and spawnKnown>0 and pilotKnown>0
      and (hasOverride<=0 or seat>0.5) then 1 else 0);
    duplicate=noEvent(if occupied>0 then valid else 0);
    side=member.side;
    blue=noEvent(if abs(side)<=0 then 1 else 0);
    number=noEvent(if blue>0 then blueBefore+1 else seat-blueBefore+1);
    nextBlue=blueBefore+blue;
  end FleetSeat;

  model FleetPlacement "Swap a displaced preset pilot onto the lead's original spawn"
    input Real seat, selected, occupant, fly;
    output Real source "Index in the original lineup, or -1 for the selected point";
    output Real manual;
  equation
    source=noEvent(if selected<=0 then seat elseif seat<0.5 then -1
      elseif abs(seat-occupant)<0.5 then 0 else seat);
    manual=noEvent(if fly>0 and seat<0.5 then 1 else 0);
  end FleetPlacement;

  model FleetSlot "The lead owns the flight profile. Support pilots may share one override or select individually"
    input Real seat, count, overrides;
    output Real valid, lead, profile "A negative profile uses the flight setting";
  equation
    lead=noEvent(if seat<0.5 then 1 else 0);
    valid=noEvent(if overrides<=1 or abs(overrides+1-count)<0.5 then 1 else 0);
    profile=noEvent(if lead>0 or overrides<=0 then -1 elseif overrides<1.5 then 0 else seat-1);
  end FleetSlot;

  model FleetCamera "Start with the pilot, in the cockpit, or framing both sides"
    input Real manual, armed, cockpit, wide;
    output Real view "0 follow, 1 cockpit, 2 wide";
  equation
    view=noEvent(if manual<=0 then (if wide>0 then 2 else 0)
      elseif armed>0 or cockpit>0 then 1 else 0);
  end FleetCamera;

  model FleetAddition "Offer the next unoccupied start and cycle through the available controllers"
    input Real count, capacity, controllers, spare;
    output Real enabled, team, controller;
  protected
    Real period;
  equation
    enabled=noEvent(if spare>0 and count<capacity and controllers>0 then 1 else 0);
    team=noEvent(1+count-2*floor(count/2));
    period=max(1,controllers);
    controller=noEvent(count-period*floor(count/period));
  end FleetAddition;

  model FleetRate "Show the loss and the final result at most at real time"
    input Real requested, showingLoss, decided;
    output Real rate;
  equation
    rate=noEvent(if showingLoss>0 or decided>0 then min(1,requested) else requested);
  end FleetRate;

  model FleetDeparture "Runway traffic stays on the departure circuit until its first climb"
    input Real starting, onRunway, climbed, departing;
    output Real nextDeparture;
  equation
    nextDeparture=noEvent(if starting>0 then onRunway elseif climbed>0 then 0 else departing);
  end FleetDeparture;

  model FleetDispatch "Hold both commands across the same pilot sample window"
    input Real sampling, manual, departing, changed;
    output Real sendDamage, follow;
  equation
    sendDamage=noEvent(if sampling>0 and changed>0 then 1 else 0);
    follow=noEvent(if sampling>0 and manual<=0 and departing<=0 then 1 else 0);
  end FleetDispatch;

  model FleetNotice "Acknowledge a rejected launch on the press edge only"
    input Real tapped, previousRack, rack, missiles, low;
    output Real message "0 none, 1 empty, 2 low, 3 cycling";
  equation
    message=noEvent(if tapped<=0 or abs(previousRack-rack)>0 then 0
      elseif missiles<=0 then 1 elseif low>0 then 2 else 3);
  end FleetNotice;

  model FleetPublication "Do not defer initialization, pauses, pilot notices or fresh instrument text"
    input Real starting, rate, message, detail;
    output Real immediate;
  equation
    immediate=noEvent(if starting>0 or rate<=0 or message>0 or detail>0 then 1 else 0);
  end FleetPublication;

  model FleetEmitter "Only a mounted gun on a live aircraft can flash"
    input Real seat, elapsed(unit="s"), health, flash(unit="s"), mounted;
    output Real active, cannon, muzzle, seed;
  equation
    active=noEvent(if health>0 then 1 else 0);
    cannon=noEvent(if mounted>0 then active else 0);
    muzzle=noEvent(if flash>0 then cannon else 0);
    seed=seat+elapsed;
  end FleetEmitter;

  model SurfaceEmitter "Stable wake identity across camera handoffs, even after a surface detaches"
    input Real seat, surface, health, hasEmitter;
    output Real active, useEmitter, seed;
  protected
    FleetComponent condition;
  equation
    condition.health=health;
    active=condition.damaged;
    useEmitter=noEvent(if hasEmitter>0 then condition.detached else 0);
    seed=8*seat+surface;
  end SurfaceEmitter;

  constant Integer tracerPeriod=4 "Rounds per visible trail in the arcade magazine";

  model CannonFlash "Visual timing of an arcade burst, independent of the rendering cadence"
    input Real rounds "Rounds remaining before this sample";
    output Real duration(unit="s"), tracer;
  equation
    duration=0.07;
    tracer=noEvent(if rounds-tracerPeriod*floor(rounds/tracerPeriod)<0.5 then 1 else 0);
  end CannonFlash;
end FleetSetup;
