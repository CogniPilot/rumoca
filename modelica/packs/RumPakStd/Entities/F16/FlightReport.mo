within RumPakStd.Entities.F16;
model FlightReport "COM2 transmission requests from consecutive committed aircraft observations"
  input Real health, previousHealth, engine "Remaining percentage";
  input Real threat, previousThreat, departing, previousDeparting;
  input Real trackingTarget, previousTracking, firing, previousFiring;
  input Real hasTarget, previousTarget, terrain, previousTerrain;
  output Real hit, fire, incoming, clear, airborne, tracking, guns, contact;
  output Real closeCall "The wing pilot reports the recovery";
protected
  Real live;
equation
  live=noEvent(if health>0 then 1 else 0);
  hit=noEvent(if health<previousHealth and engine>=35 then live else 0);
  fire=noEvent(if health<previousHealth and engine<35 then live else 0);
  incoming=noEvent(if threat>previousThreat then live else 0);
  clear=noEvent(if threat<previousThreat and abs(health-previousHealth)<0.5 then live else 0);
  airborne=noEvent(if departing<previousDeparting then live else 0);
  tracking=noEvent(if trackingTarget>previousTracking then live else 0);
  guns=noEvent(if firing>previousFiring then live else 0);
  contact=noEvent(if hasTarget>previousTarget then live else 0);
  closeCall=noEvent(if terrain<previousTerrain and threat<=0 then live else 0);
end FlightReport;
