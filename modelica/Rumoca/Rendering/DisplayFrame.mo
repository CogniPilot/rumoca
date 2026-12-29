within Rumoca.Rendering;
model DisplayFrame "Visibility and update deadlines for cockpit glass and instruments"
  input Real forward(unit="m"), up(unit="m"), starboard(unit="m")
    "Eye position in aircraft local coordinates";
  input Real available, crashTime, gpu, changed;
  input Real now(unit="ms"), hudTime(unit="ms"), panelTime(unit="ms");
  output Real active, paintHud, paintPanel;
protected
  Real distanceSquared, period;
equation
  distanceSquared = (forward - 2.7)^2 + (up - 0.9)^2 + starboard^2;
  active = noEvent(if available > 0 and crashTime < 0 and distanceSquared < 144 then 1 else 0);
  period = noEvent(if gpu > 0 then 15 else 32);
  paintHud = noEvent(if changed > 0 or now - hudTime >= period then active else 0);
  paintPanel = noEvent(if changed > 0 or now - panelTime >= 100 then paintHud else 0);
end DisplayFrame;
