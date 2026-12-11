within Rumoca.GNSS;
function receiveL1 "One GPS L1 receiver observation and its geometry query count"
  input GpsSky sky;
  input Real antenna[3](each unit="m");
  input Real surfaces[:,15] "World facade rows issued by packSurface";
  input Real elevationMask(unit="rad") = 0;
  input Real receiverClockBias(unit="s") = 0;
  input Real receiverSensitivity(min=0) = 1e-6;
  output L1Observation observation;
  output Integer casts;
protected
  Real paths[size(surfaces,1)+1,6];
  Boolean locked;
  Integer reflections;
  Real firstEcho,rangeBias,power,phase;
algorithm
  (paths,casts) := traceL1Paths(sky,antenna,surfaces,elevationMask);
  reflections := 0;
  firstEcho := 0;
  for i in 2:size(paths,1) loop
    if paths[i,2] > 0 then
      firstEcho := if reflections == 0 then paths[i,1] else min(firstEcho,paths[i,1]);
      reflections := reflections+1;
    end if;
  end for;
  (locked,rangeBias,power,phase) := l1CodeTracking(paths,receiverSensitivity);
  observation := L1Observation(locked,paths[1,2] > 0,reflections,firstEcho,
    if locked then sky.range+lightSpeed*(receiverClockBias-sky.l1ClockCorrection)+rangeBias else 0,
    if locked then rangeBias else 0,
    if locked then 10*log10(power) else 0,phase);
end receiveL1;
