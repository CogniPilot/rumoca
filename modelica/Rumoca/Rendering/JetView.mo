within Rumoca.Rendering;
model JetView "Jet refraction volume, camera vibration and projected capture bounds"
  input Real bodyX, bodyY, bodyZ, eyeX, eyeY, eyeZ;
  input Real age(unit="s"), intensity, reducedMotion;
  input Real screenWidth, screenHeight, projectedX, projectedY;
  output Real visible, power, span, diameter, centerX, centerY, centerZ;
  output Real shake, pitch, yaw;
  output Real captureWidth, captureHeight, left, bottom;
protected
  Real range_m, fade, vibration, x, y;
equation
  range_m = sqrt((bodyX-eyeX)^2 + (bodyY-eyeY)^2 + (bodyZ-eyeZ)^2);
  fade = min(1, max(0, (range_m-30)/85));
  power = intensity * (1 - fade*fade*(3 - 2*fade));
  visible = noEvent(if range_m > 6 and power > 0.01 then 1 else 0);
  span = 5 + 12*power;
  diameter = 4;
  centerX = -7.43 - span/2;
  centerY = -0.10;
  centerZ = 0;
  vibration = 0.0017*power*power*noEvent(if range_m < 6 then 0.28 else 1);
  shake = noEvent(if reducedMotion > 0 or vibration < 0.00001 then 0 else vibration);
  pitch = shake * (0.62*sin(68*age) + 0.38*sin(97*age));
  yaw = shake * (0.42*sin(57*age) + 0.25*sin(81*age));
  captureWidth = min(512, screenWidth);
  captureHeight = min(384, screenHeight);
  x = noEvent(floor(((1+projectedX)*screenWidth - captureWidth)/2 + 0.5));
  y = noEvent(floor(((1+projectedY)*screenHeight - captureHeight)/2 + 0.5));
  left = min(screenWidth-captureWidth, max(0, x));
  bottom = min(screenHeight-captureHeight, max(0, y));
end JetView;
