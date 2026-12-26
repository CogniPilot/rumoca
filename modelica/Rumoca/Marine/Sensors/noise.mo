within Rumoca.Marine.Sensors;
function noise "Repeatable zero-mean instrument noise, independently keyed by sample and channel"
  input Real t;input Integer channel;output Real n;
algorithm
  n:=2*(mod(43758.5453*sin(12.9898*channel+78.233*(t+1)),1)-.5);
end noise;
