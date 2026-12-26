within RumPakStd.Entities.Piccard;
function thrusterWaveHeights "Sample one wave tile at the six moving propeller disks"
  input Real tile[32,32], positions[6,3];
  output Real heights[6];
algorithm
  for rotor in 1:6 loop
    heights[rotor]:=Rumoca.Marine.Environment.seaHeight(tile,positions[rotor,1],positions[rotor,2]);
  end for;
end thrusterWaveHeights;
