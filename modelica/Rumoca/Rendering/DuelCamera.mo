within Rumoca.Rendering;
model DuelCamera "Track a pair of aircraft through a close pass with a bounded pan rate"
  input Real east, north, altitude, targetEast, targetNorth, targetAltitude;
  input Real eyeX, eyeY, eyeZ "Camera in scene coordinates";
  input Real priorX, priorY, priorZ, elapsed, previous, aspect, yaw, lift;
  output Real valid, alongX, alongY, alongZ;
  output Real cameraX, cameraY, cameraZ, aimX, aimY, aimZ;
protected
  Real dx, dy, dz, distance, separation, norm, dt, fx, fy, fz;
  Real crossX, crossY, crossZ, crossNorm, axisX, axisY, axisZ;
  Real cosine, turn, ca, sa, offset, rightScale, baseX, baseY, baseZ;
  Real pitch, tilt, heading, look;
equation
  // Scene coordinates are east, up and south. The last direction belongs
  // to the view, so changing focus or seeking starts a fresh track.
  dx = targetEast - east;
  dy = targetAltitude - altitude;
  dz = north - targetNorth;
  separation = sqrt(dx*dx + dy*dy + dz*dz);
  valid = noEvent(if separation >= 1 then 1 else 0);
  norm = max(1, separation);
  fx = dx/norm;
  fy = dy/norm;
  fz = dz/norm;
  dt = elapsed - previous;
  crossX = priorY*fz - priorZ*fy;
  crossY = priorZ*fx - priorX*fz;
  crossZ = priorX*fy - priorY*fx;
  crossNorm = sqrt(crossX*crossX + crossY*crossY + crossZ*crossZ);
  axisX = noEvent(if crossNorm < 1e-5 then 0 else crossX/max(1e-5,crossNorm));
  axisY = noEvent(if crossNorm < 1e-5 then 1 else crossY/max(1e-5,crossNorm));
  axisZ = noEvent(if crossNorm < 1e-5 then 0 else crossZ/max(1e-5,crossNorm));
  cosine = min(1, max(-1, priorX*fx + priorY*fy + priorZ*fz));
  turn = min(3.4*max(0,dt), acos(cosine));
  ca = cos(turn);
  sa = sin(turn);
  offset = (1-ca)*(axisX*priorX + axisY*priorY + axisZ*priorZ);
  alongX = noEvent(if dt < 0 or dt > 0.25 then fx else priorX*ca + (axisY*priorZ - axisZ*priorY)*sa + axisX*offset);
  alongY = noEvent(if dt < 0 or dt > 0.25 then fy else priorY*ca + (axisZ*priorX - axisX*priorZ)*sa + axisY*offset);
  alongZ = noEvent(if dt < 0 or dt > 0.25 then fz else priorZ*ca + (axisX*priorY - axisY*priorX)*sa + axisZ*offset);
  distance = sqrt((eyeX-east)^2 + (eyeY-altitude)^2 + (eyeZ+north)^2);
  rightScale = min(0.29, 0.36*aspect)/max(1e-12,sqrt(alongX^2 + alongZ^2));
  baseX = east - distance*(alongX + rightScale*alongZ);
  baseY = max(1, altitude + distance*(0.15-alongY));
  baseZ = -north - distance*(alongZ-rightScale*alongX);
  look = noEvent(if abs(yaw)+abs(lift) > 0 then 1 else 0);
  pitch = atan2(altitude-baseY, max(1e-12, sqrt((east-baseX)^2 + (north+baseZ)^2)));
  tilt = pitch - (1.56+pitch)*lift/1.5707963267948966;
  heading = atan2(east-baseX, -north-baseZ) + yaw;
  cameraX = noEvent(if look > 0 then east-distance*cos(tilt)*sin(heading) else baseX);
  cameraY = noEvent(if look > 0 then max(1,altitude-distance*sin(tilt)) else baseY);
  cameraZ = noEvent(if look > 0 then -north-distance*cos(tilt)*cos(heading) else baseZ);
  aimX = east + (1-look)*alongX*distance*1.12;
  aimY = altitude + (1-look)*alongY*distance*1.12;
  aimZ = -north + (1-look)*alongZ*distance*1.12;
end DuelCamera;
