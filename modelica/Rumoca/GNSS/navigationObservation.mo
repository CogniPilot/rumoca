within Rumoca.GNSS;
function navigationObservation "Pack a known satellite position and its measured pseudorange"
  input Real satelliteEnu[3](each unit="m") "Known orbit expressed in the scenario frame";
  input GpsSky sky;
  input L1Observation measurement;
  output Real row[5] "Satellite position, corrected pseudorange, and relative weight";
algorithm
  row := cat(1,satelliteEnu,{measurement.pseudorange+lightSpeed*sky.l1ClockCorrection,
    if measurement.available then 10^(min(0,measurement.relativePowerDb)/10) else 0});
end navigationObservation;
