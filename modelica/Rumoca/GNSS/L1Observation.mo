within Rumoca.GNSS;
record L1Observation "GPS L1 C/A measurement and path metadata at a receiver"
  Boolean available "The receiver has a tracked measurement";
  Boolean directVisible "The direct ray reached the receiver";
  Integer reflections;
  Real firstEchoExcess(unit="m") "Shortest reflected length in excess of the direct geometry";
  Real pseudorange(unit="m");
  Real codeBias(unit="m");
  Real relativePowerDb "Tracked prompt power in dB relative to unobstructed reception";
  Real relativeCarrierPhase(unit="rad");
end L1Observation;
