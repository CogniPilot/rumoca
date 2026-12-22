within RumPakStd.Worlds.Outdoor.Ocean.Harbor;
function exposure "Approximate incident wave transmission inside the southern cove"
  input Real east,north;
  output Real gain;
algorithm
  gain:=.32+.68*Rumoca.Marine.Sailing.Shore.smoothStep(
    (sqrt(((east-46)/27)^2+((north-17)/16)^2)-.45)/.65);
end exposure;
