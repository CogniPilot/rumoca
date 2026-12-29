within Rumoca.Rendering;
model RasterLighting "Sun direction, twilight tint and underwater lighting for a scene view"
  input Real sunEast, sunNorth, sunUp, yUp, hasSun, sky, storm;
  input Real eyeHeight, shafts;
  output Real sourceX, sourceY, sourceZ, eyeDepth, shaftGain;
  output Real red, green, blue, strength;
  output Real castsShadow "Sun above the shadow-map horizon, independent of scene orientation";
protected
  Real t, daylight, dusk;
equation
  sourceX = noEvent(if hasSun > 0 then sunEast else 0.4);
  sourceY = noEvent(if hasSun <= 0 then 0.8 else if yUp > 0 then sunUp else sunNorth);
  sourceZ = noEvent(if hasSun <= 0 then 0.3 else if yUp > 0 then -sunNorth else sunUp);
  castsShadow = noEvent(if hasSun <= 0 or sunUp > 0.025 then 1 else 0);
  eyeDepth = max(0, -eyeHeight);
  shaftGain = noEvent(if storm > 0 then 0 else shafts);
  t = min(1, max(0, (sunUp + 0.04) / 0.66));
  daylight = t*t*(3 - 2*t);
  dusk = noEvent(if hasSun > 0 and sky > 0 then
    daylight*(1 - min(1, max(0, (sunUp - 0.045) / 0.35))) else 0);
  red = 1 + 0.18*dusk;
  green = 1 - 0.20*dusk;
  blue = 1 - 0.42*dusk;
  strength = noEvent(if hasSun <= 0 or sky <= 0 then 1
    else if storm > 0 then 0.52*daylight else daylight);
end RasterLighting;
