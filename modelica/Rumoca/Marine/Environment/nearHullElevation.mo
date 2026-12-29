within Rumoca.Marine.Environment;
function nearHullElevation "Sample the bound wake in the same coordinates as the water surface"
  input Real sources[14,6],pose[4],velocity[2],point[2];
  output Real elevation;
protected
  Real relative[2];
algorithm
  relative:=point-pose[1:2];
  elevation:=if (abs(pose[3])+abs(pose[4]))>.5 and relative*relative<3.8^2 then
    Rumoca.Marine.Environment.BowWavePatch.potentialHead(relative*pose[3:4],relative*{-pose[4],pose[3]},velocity,sources) else 0;
end nearHullElevation;
