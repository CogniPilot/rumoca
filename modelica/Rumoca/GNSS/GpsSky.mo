within Rumoca.GNSS;
record GpsSky "GPS look direction and reference observation at the reception epoch"
  Integer prn;
  Boolean inFitInterval;
  Boolean healthy;
  Real azimuth(unit="rad") "Clockwise from local north";
  Real elevation(unit="rad") "Above the local horizon";
  Real lineOfSightEnu[3] "Unit direction from receiver toward satellite";
  Real range(unit="m");
  Real l1ClockCorrection(unit="s");
end GpsSky;
