within Rumoca.Rendering;
model DisplayCamera "Nose lens relative to a forward +X aircraft and a -Z optical axis"
  input Real now(unit="ms"), previous(unit="ms"), changed, low;
  input Real period(unit="ms"), slowPeriod(unit="ms"), depression(unit="rad");
  output Real capture, yaw(unit="rad"), pitch(unit="rad");
protected
  Real interval;
equation
  interval = noEvent(if low > 0 then slowPeriod else period);
  capture = noEvent(if changed > 0 or now - previous >= interval then 1 else 0);
  yaw = -1.5707963267948966;
  pitch = -depression;
end DisplayCamera;
