within RumPakStd.Entities.F16;
model RadioValidity "A queued transmission must still describe the current committed observations"
  input Real now(unit="s"), deadline(unit="s");
  input Real health, hasTrack, hasTarget, threat;
  input Real subjectHealth, subjectThreat, subjectTerrain "Pilot named by a recovery call";
  output Real live, tracking, contact, incoming, clear, recovered;
equation
  live = noEvent(if now < deadline and health > 0 then 1 else 0);
  tracking = noEvent(if hasTrack > 0 then live else 0);
  contact = noEvent(if hasTarget > 0 then live else 0);
  incoming = noEvent(if threat > 0 then live else 0);
  clear = live - incoming;
  recovered = noEvent(if subjectHealth > 0 and subjectThreat <= 0 and subjectTerrain <= 0 then live else 0);
end RadioValidity;
