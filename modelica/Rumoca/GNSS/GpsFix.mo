within Rumoca.GNSS;
record GpsFix "Weighted pseudorange estimate in the scenario ENU frame"
  Boolean valid;
  Real antennaEnu[3](each unit="m");
  Real clockBias(unit="s");
  Integer satellites;
  Real residualRms(unit="m");
end GpsFix;
