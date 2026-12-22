within Rumoca.Worlds.Ocean.Harbor;
function exposure "Approximate incident wave transmission inside the southern cove"
  input Real east,north;
  output Real gain;
algorithm
  gain:=.32+.68*Rumoca.Marine.Sailing.Shore.smoothStep(
    (sqrt(((east-41)/17)^2+((north-19)/13)^2)-.45)/.65);
end exposure;
