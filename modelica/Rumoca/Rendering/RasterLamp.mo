within Rumoca.Rendering;
model RasterLamp "Select visible local lamps and project their cones into world space"
  input Real eyeX, eyeY, eyeZ;
  input Real originX, originY, originZ;
  input Real targetX, targetY, targetZ;
  input Real power, radius, angle, spot, enabled;
  input Real localLamp, beacon;
  output Real axisX, axisY, axisZ, cone, reach, eyeRange, intensity;
protected
  Real dx, dy, dz, axisLength, vx, vy, vz, alignment, gain;
equation
  dx = targetX - originX;
  dy = targetY - originY;
  dz = targetZ - originZ;
  axisLength = max(1e-15, sqrt(dx*dx + dy*dy + dz*dz));
  axisX = dx / axisLength;
  axisY = dy / axisLength;
  axisZ = dz / axisLength;
  cone = noEvent(if spot > 0 then cos(angle) else -1);
  reach = noEvent(if radius > 0 then radius else 24);
  vx = eyeX - originX;
  vy = eyeY - originY;
  vz = eyeZ - originZ;
  eyeRange = sqrt(vx*vx + vy*vy + vz*vz);
  alignment = max(0, (vx*axisX + vy*axisY + vz*axisZ) / max(1e-15, eyeRange));
  gain = noEvent(if beacon > 0 then (0.22 + 0.40 * alignment^112) / 720 else 1);
  intensity = noEvent(if enabled > 0 and (localLamp <= 0 or eyeRange < reach + 8)
    then max(0, power) * gain else 0);
end RasterLamp;
