within Rumoca.GNSS;
block GpsSatellite "One broadcast record observed from an ECEF antenna"
  parameter GpsEphemeris nav;
  parameter Integer week;
  parameter Real startTow(unit="s");
  parameter Real enuRotation[3,3];
  input Real antennaEcef[3](each unit="m");
  output GpsSky sky;
  output Boolean aboveHorizon;
equation
  sky = gpsLook(nav,week,startTow+time,antennaEcef,enuRotation);
  aboveHorizon = sky.inFitInterval and sky.healthy and sky.elevation > 0;
end GpsSatellite;
