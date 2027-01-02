within Rumoca.Weather;
model Illumination "Sun, lunar fill and direct light in ENU for presets and UTC"
  input Real preset "0 day, 1 sunset, 2 moonlit, 3 night, 4 cycle, 5 UTC";
  input Real clock_s, storm;
  input Real sunE, sunN, sunU, moonE, moonN, moonU, fraction;
  output Real east, north, up, lunarEast, lunarNorth, lunarUp, phase, moonlight;
  output Real direct, fill, warm;
protected
  Real arc, gain, daylight;
equation
  arc=noEvent(if preset < 0.5 then 0.9 elseif preset < 1.5 then 0.055
    elseif preset < 3.5 then -1 else clock_s/240);
  gain=1/sqrt(1+0.32*0.32);
  east=noEvent(if preset > 4.5 then sunE else cos(arc)*gain);
  north=noEvent(if preset > 4.5 then sunN else 0.32*gain);
  up=noEvent(if preset > 4.5 then sunU else sin(arc)*gain);
  phase=noEvent(if preset > 4.5 then fraction elseif abs(preset-2)<0.5 then 1 else 0);
  lunarEast=noEvent(if preset > 4.5 then moonE else -east);
  lunarNorth=noEvent(if preset > 4.5 then moonN else -north);
  lunarUp=noEvent(if preset > 4.5 then moonU else -up);
  moonlight=phase*max(0,lunarUp);
  daylight=max(0,up);
  direct=(0.12*moonlight+3.1*daylight)*(1-0.55*storm);
  fill=(0.018+0.252*moonlight+1.43*daylight)*(1-0.4*storm);
  warm=min(1,max(0,(0.23-up)/0.11));
  annotation(Documentation(info="<html>
<p>Use preset 5 to pass through the supplied Sun and Moon directions in east, north and
up coordinates and the illuminated lunar fraction. Preset 4 advances a synthetic cycle
using elapsed seconds. Direct and fill outputs are relative lighting weights for a
scene.</p>
</html>"));
end Illumination;
