within Rumoca.Marine.Sensors;
partial function BeamRange "First return along a unit direction, or the range limit"
  input Real o[3] "Origin in world metres";
  input Real d[3] "Unit direction in the same frame";
  input Real limit "Maximum distance in metres";
  output Real distance "Distance to the first return in metres";
end BeamRange;
