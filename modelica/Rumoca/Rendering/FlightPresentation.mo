within Rumoca.Rendering;
package FlightPresentation "Present committed formation snapshots without changing simulation time"

  model PilotCue "The start and end of a flash, changes in health and stores require a cut"
    input Real previousHealth,health,previousRack,rack,previousFlash,flash;
    input Real previousChaff,chaff,previousFlares,flares;
    output Real changed;
  equation
    changed = noEvent(if abs(previousHealth-health) > 0 or abs(previousRack-rack) > 0
      or (abs(previousFlash) > 0 and abs(flash) <= 0) or (abs(previousFlash) <= 0 and abs(flash) > 0)
      or abs(previousChaff-chaff) > 0 or abs(previousFlares-flares) > 0 then 1 else 0);
  end PilotCue;

  model FormationFrame "Keep the display phase during jitter and never interpolate across discrete events"
    input Real nowMs,dueMs,budgetMs "Worker time, current deadline and per-tick wall budget in milliseconds";
    input Real forced,hasPrevious,previousFocus,focus,previousWinner,winner;
    input Real previousCount,count,pilotCue,previousEvent,latestEvent;
    input Real previousElapsed,elapsed,earlier,later "Arena clock and sample clock pairs in seconds";
    output Real publish,nextDueMs,blend;
  protected
    Real periodMs,toleranceMs,cut;
  equation
    periodMs = 1000/120;
    toleranceMs = 1e-6;
    cut = noEvent(if hasPrevious <= 0 or elapsed <= previousElapsed or abs(previousFocus-focus) > 0
      or abs(previousWinner-winner) > 0 or abs(previousCount-count) > 0 or pilotCue > 0 then 1 else 0);
    publish = noEvent(if cut > 0 or forced > 0 or nowMs >= dueMs or budgetMs+toleranceMs >= periodMs then 1 else 0);
    nextDueMs = noEvent(if hasPrevious <= 0 or nowMs >= dueMs+periodMs then nowMs+periodMs
      else if nowMs >= dueMs then dueMs+periodMs else dueMs);
    blend = noEvent(if cut <= 0 and abs(previousEvent-latestEvent) <= 0 and budgetMs > periodMs+toleranceMs
      and later > earlier and 1000*(later-earlier) <= budgetMs+toleranceMs then 1 else 0);
  end FormationFrame;

  model FlightSample "Use the same display fraction for the arena clock and each continuous track coordinate"
    input Real earlier,later,fraction;
    output Real value;
  equation
    value = earlier + fraction*(later-earlier);
  end FlightSample;

  model ExhaustHeat "Stop the exhaust distortion when the aircraft is lost"
    input Real crashTime,jetIntensity;
    output Real heat;
  equation
    heat = noEvent(if crashTime < 0 then jetIntensity else 0);
  end ExhaustHeat;

  model EffectFrame "A rewind starts a new event stream. A camera cut discards only the old pilot's impulse"
    input Real elapsed, previous, focus, previousFocus;
    output Real rewind, cut;
  equation
    rewind=noEvent(if elapsed<previous then 1 else 0);
    cut=noEvent(if abs(focus-previousFocus)>0.5 then 1 else rewind);
  end EffectFrame;

  model ImpactEvent "Only a new surface hit on the subject can shake the camera"
    input Real id, seen, plane, focus, part, spark, burst;
    output Real selected, nextSeen;
  equation
    nextSeen=max(id,seen);
    selected=noEvent(if id>seen and abs(plane-focus)<0.5 and part>=0 and (spark>0 or burst>0)
      then 1 else 0);
  end ImpactEvent;

  model ImpactMotion "A shared wide view and reduced motion suppress the subject's vibration"
    input Real elapsed, started, strength, health, integrity, reduced, sharedView;
    output Real enabled, age;
  equation
    enabled=noEvent(if reduced>0 or sharedView>0 then 0
      elseif strength>0 or health<100 or integrity<100 then 1 else 0);
    age=noEvent(if strength>0 then elapsed-started else 0);
  end ImpactMotion;

  model BreakupEvent "Separate a single surface or the remaining body and its attached parts"
    input Real id, seen, detach, lost, fuel, altitude, clearance;
    output Real nextSeen, spawn, hull, ground;
  equation
    nextSeen=max(id,seen);
    spawn=noEvent(if id>seen and (detach>0 or lost>0 or fuel>0) then 1 else 0);
    hull=noEvent(if detach>0 then 0 else spawn);
    ground=altitude-clearance;
  end BreakupEvent;

  model BreakupPiece "The central body has index zero. A previous separation must not be replayed at loss"
    input Real hull, part, surface, health;
    output Real release, piece;
  equation
    release=noEvent(if hull>0 then (if health>0 then 1 else 0)
      elseif abs(part-surface)<0.5 then 1 else 0);
    piece=surface+1;
  end BreakupPiece;

  model FragmentStart "Level the resting fragment about its original forward azimuth"
    input Real east, north, altitude, ground;
    output Real yaw(unit="rad"), clearance(unit="m");
  equation
    yaw=atan2(north,east);
    clearance=altitude-ground;
  end FragmentStart;

  model FragmentFrame "Retain the central body of the aircraft still being followed"
    input Real elapsed, started, piece, plane, focus;
    output Real age(unit="s"), subject, retire;
  equation
    age=elapsed-started;
    subject=noEvent(if abs(plane-focus)<0.5 and abs(piece)<0.5 then 1 else 0);
    retire=noEvent(if age>8 and subject<=0 then 1 else 0);
  end FragmentFrame;

  model FragmentSupport "Sample local terrain on approach and cache support after rotation has settled"
    input Real visible, altitude, ground, contact, rest;
    output Real support, settled;
  equation
    support=noEvent(if visible>0 and (contact>0 or altitude-ground<10) then 1 else 0);
    settled=noEvent(if rest>=1 then 1 else 0);
  end FragmentSupport;

  model SpectatorFrame "A live subject or a retired hull can own the follow camera"
    input Real elapsed, since, health, reduced;
    output Real watching, live, age(unit="s");
  equation
    watching=noEvent(if since>=0 then 1 else 0);
    live=noEvent(if health>0 then watching else 0);
    age=noEvent(if reduced>0 then 0 else max(0,elapsed-since));
  end SpectatorFrame;

  model DamageBinding "A recycled mesh must repaint even if the new pilot has the same number of marks"
    input Real seat, owner, count, marks, rewind, texture;
    output Real clear, paint;
  equation
    clear=noEvent(if abs(owner-seat)>0.5 or count>marks or rewind>0 then 1 else 0);
    paint=noEvent(if texture>0 and marks>0 and (clear>0 or count<marks) then 1 else 0);
  end DamageBinding;

  model DamageRay "Keep a swept path intact. For a proximity hit, project inward from the indicated side"
    input Real swept, x0, y0, z0, x1, y1, z1, nx, ny, nz "Local forward, left, up";
    output Real startX, startY, startZ, endX, endY, endZ;
  protected
    Real reach(unit="m");
  equation
    reach=noEvent(if swept>0 then 0 else 4);
    startX=x0+reach*nx;
    startY=y0+reach*ny;
    startZ=z0+reach*nz;
    endX=x1-reach*nx;
    endY=y1-reach*ny;
    endZ=z1-reach*nz;
  end DamageRay;

  model DamageStamp "Keep paint on the entry face, just outside the struck surface"
    input Real incidence;
    output Real orientation, standOff(unit="m");
  equation
    orientation=noEvent(if incidence>0 then -1 else 1);
    standOff=0.003*orientation;
  end DamageStamp;
end FlightPresentation;
