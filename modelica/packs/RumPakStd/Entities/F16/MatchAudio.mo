// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.F16;
package MatchAudio "Present committed formation events to one listener"
  model SoundFrame "Silence seeker cues after a loss and clear event cursors at a replay boundary"
    input Real elapsed(unit="s"), previousElapsed(unit="s");
    input Real finished, wasFinished, health, tone;
    output Real restart, audibleTone;
  equation
    restart=noEvent(if elapsed<previousElapsed or finished<wasFinished then 1 else 0);
    audibleTone=noEvent(if finished<=0 and health>0 then tone else 0);
  end SoundFrame;

  model SoundBurst "A released trigger immediately rearms the next cannon burst"
    input Real elapsed(unit="s"), lastStart(unit="s") "Negative between bursts";
    input Real spacing(unit="s"), flash;
    output Real fire, nextStart(unit="s");
  equation
    fire=noEvent(if flash>0 and (lastStart<0 or elapsed-lastStart>=spacing) then 1 else 0);
    nextStart=noEvent(if flash<=0 then -1 elseif fire>0 then elapsed else lastStart);
  end SoundBurst;

  model SoundShot "Only new missiles emit launch sounds, filtered through the listener's canopy"
    input Real id, seen, missile, owner, focus, cockpit, hasInterior;
    output Real launch, interior;
  equation
    launch=noEvent(if missile>0 and id>seen then 1 else 0);
    interior=noEvent(if abs(owner-focus)<0.5 and cockpit>0 and hasInterior>0 then launch else 0);
  end SoundShot;

  model SoundEvent "Listener-only confirmations and direct impacts on the focused aircraft"
    input Real id, seen, plane, focus, cockpit, manual, speech, burst, damaged, hasInterior;
    output Real fresh, confirmation, interior;
  protected
    Real own;
  equation
    fresh=noEvent(if id>seen then 1 else 0);
    own=noEvent(if abs(plane-focus)<0.5 then fresh else 0);
    confirmation=noEvent(if cockpit>0 and manual>0 and speech>0 then own else 0);
    interior=noEvent(if burst>0 and damaged>0 and hasInterior>0 then own else 0);
  end SoundEvent;

  model RadioContact "COM2 reports only an armed lock and the start of a firing interval"
    input Real lock, missiles, flash;
    output Real tracking, firing;
  equation
    tracking=noEvent(if lock>=1 and missiles>0 then 1 else 0);
    firing=noEvent(if flash>0 then 1 else 0);
  end RadioContact;

  model RadioReply "A free wingman replies first, with a stable roster tie break"
    input Real team, receiverTeam, health, previousHealth, seat, focus, speaker;
    output Real friendly, down, out, preference;
  protected
    Real lost, busy, focused;
  equation
    friendly=noEvent(if abs(team-receiverTeam)<0.5 then 1 else 0);
    lost=noEvent(if health<=0 and previousHealth>0 then 1 else 0);
    down=friendly*lost;
    out=lost-down;
    busy=noEvent(if abs(speaker-seat)<0.5 then 1 else 0);
    focused=noEvent(if abs(focus-seat)<0.5 then 1 else 0);
    preference=noEvent(if health>0 then friendly*(4-2*busy-focused) else 0);
  end RadioReply;

  model RadioClip "Recorded cue boundaries are centiseconds. A live render replaces only the selected line"
    input Real first, after, samples, check;
    output Real offset(unit="s"), duration(unit="s"), waitMs(unit="ms");
  equation
    offset=noEvent(if samples>0 then 0 else first/100);
    duration=noEvent(if samples>0 then samples/24000 else max(0,after-first)/100);
    waitMs=noEvent(if check>0 then 24000 else 900);
  end RadioClip;

  model RadioRoster "Assign a take and a role from the roster in seat order"
    input Real seat, team, total, capacity, blue, blueBefore, lead, home;
    output Real valid, index, named, wing, warm, nextBlue;
  protected
    RadioVoice take;
    Real localSide;
  equation
    valid=noEvent(if total<=capacity and team>=1 and team<=2 then 1 else 0);
    take.team=team;
    take.capacity=capacity;
    take.ordinal=noEvent(if team<1.5 then blueBefore else seat-blueBefore);
    take.opponents=noEvent(if team<1.5 then total-blue else blue);
    nextBlue=noEvent(if team<1.5 then blueBefore+1 else blueBefore);
    index=take.index;
    named=take.named;
    localSide=noEvent(if abs(team-home)<0.5 then 1 else 0);
    wing=noEvent(if abs(seat-lead)>0.5 then localSide else 0);
    warm=localSide*named;
  end RadioRoster;

  model RadioListener "A pilot keeps the home channel while spectators follow the current aircraft"
    input Real manualSeat, focus;
    output Real lead, receiver;
  equation
    lead=max(0,manualSeat);
    receiver=noEvent(if manualSeat>=0 then manualSeat else focus);
  end RadioListener;

  model RadioCycle "Discard old calls at a handoff, with no join announcements for a change of spectator camera"
    input Real team, previousTeam, restart, requestCheck, winner, previousWinner, speakerHealth;
    output Real retune, clearQueue, check, collect, conclude, victory, interrupt;
  protected
    Real first;
  equation
    first=noEvent(if previousTeam<1 then 1 else 0);
    retune=noEvent(if abs(team-previousTeam)>0.5 then 1 else 0);
    clearQueue=max(retune,restart);
    check=noEvent(if winner>=0 then 0 elseif first>0 or restart>0 then 1 else requestCheck);
    collect=noEvent(if clearQueue<=0 and previousWinner<0 then 1 else 0);
    conclude=noEvent(if winner>=0 then collect else 0);
    victory=noEvent(if abs(winner-team)<0.5 then conclude else 0);
    interrupt=noEvent(if speakerHealth<=0 then 1 else 0);
  end RadioCycle;

  model RadioRequest "Reserve cooldowns across a team or a single pilot and prioritize voice previews"
    input Real seat, perSeat, priority, preview, chance;
    output Real scope, rank, optional;
  equation
    scope=noEvent(if perSeat>0 then seat else -1);
    rank=noEvent(if preview>0 then 6 else priority);
    optional=noEvent(if chance<1 then 1 else 0);
  end RadioRequest;

  model RadioDraw "Sample optional lines only after reserving their cooldown"
    input Real chance, draw;
    output Real accepted;
  equation
    accepted=noEvent(if chance>=1 or draw<chance then 1 else 0);
  end RadioDraw;

  model RadioPick "Stable maximum for one queue or roster. An equal score preserves the earlier entry"
    input Real score, best, excluded;
    output Real replace;
  equation
    replace=noEvent(if excluded<=0 and score>best then 1 else 0);
  end RadioPick;

  model VoiceSwap "A swap is its own inverse, including for the displaced pilot"
    input Real slot, target, chosen, capacity;
    output Real source;
  equation
    source=noEvent(if target<0 or target>=capacity or chosen<0 or chosen>=capacity then slot
      elseif abs(slot-target)<0.5 then chosen elseif abs(slot-chosen)<0.5 then target else slot);
  end VoiceSwap;

  model VoiceCast "Select the pilot first, then locate the wingman's choice in the changed cast"
    input Real slot, capacity, own, choice, wing, wingChoice;
    output Real source;
  protected
    VoiceSwap locateWingChoice, wingSwap, ownSwap;
  equation
    locateWingChoice.slot=wingChoice;
    locateWingChoice.target=own;
    locateWingChoice.chosen=choice;
    locateWingChoice.capacity=capacity;
    wingSwap.slot=slot;
    wingSwap.target=wing;
    wingSwap.chosen=locateWingChoice.source;
    wingSwap.capacity=capacity;
    ownSwap.slot=wingSwap.source;
    ownSwap.target=own;
    ownSwap.chosen=choice;
    ownSwap.capacity=capacity;
    source=ownSwap.source;
  end VoiceCast;

  model VoicePreview "Preview a specific pilot after a cast change, or check the team on a mode change"
    input Real lead, wing, chooseLead, chooseWing, chooseMode;
    output Real accepted, seat, check;
  equation
    accepted=noEvent(if chooseLead>0 or chooseWing>0 or chooseMode>0 then 1 else 0);
    seat=noEvent(if chooseWing>0 then wing elseif chooseLead>0 then lead else -1);
    check=noEvent(if seat<0 then accepted else 0);
  end VoicePreview;

  model SpeechRequest "Keep the radio responsive under synthesis load, allowing checks to warm the cast"
    input Real off, recorded, pending, check;
    output Real muted, live, submit;
  equation
    muted=noEvent(if off>0 then 1 else 0);
    live=noEvent(if muted>0 or recorded>0 then 0 else 1);
    submit=noEvent(if check>0 or pending<2 then live else 0);
  end SpeechRequest;

  model MatchStatus "Flight card, loss banner and result indices into the shared FlightDeck labels"
    input Real seat, focus, health, hit, burning, masked, incoming, winner, tone;
    output Real active, current, highlight, status, observer, result, cue;
  equation
    active=noEvent(if health>0 then 1 else 0);
    current=noEvent(if abs(seat-focus)<0.5 then 1 else 0);
    highlight=noEvent(if hit>0 then 1 else 0);
    status=noEvent(if active<=0 then 4 elseif burning>0 then 3 elseif masked>0 then 2
      elseif incoming>0 then 1 else 0);
    observer=noEvent(if active<=0 then 2 elseif focus>0 or winner>=0 then 1 else 0);
    result=noEvent(if winner>=0 then winner else -1);
    cue=noEvent(if winner<0 then active*tone else 0);
  end MatchStatus;

  model MatchNotice "Only the original seat sees the temporary command acknowledgement"
    input Real focus, winner, nowMs, openedMs, duration(unit="s");
    output Real visible;
  equation
    visible=noEvent(if focus<0.5 and winner<0 and openedMs>=0 and nowMs<=openedMs+duration*1000 then 1 else 0);
  end MatchNotice;

  model MatchDamage "Omit undamaged parts from the focused aircraft's telemetry"
    input Real health;
    output Real show;
  equation
    show=noEvent(if health<100 then 1 else 0);
  end MatchDamage;
end MatchAudio;
