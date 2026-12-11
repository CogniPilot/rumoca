within Rumoca.GNSS;
block GpsL1Satellite "A sampled receiver channel for one GPS satellite"
  extends GpsSatellite;
  parameter Integer nSurfaces(min=0);
  parameter Real surfaces[nSurfaces,15] "World facade rows issued by packSurface";
  parameter Real samplePeriod(unit="s",min=Modelica.Constants.small);
  parameter Real elevationMask(unit="rad");
  parameter Real receiverSensitivity(min=0);
  input Real antennaEnu[3](each unit="m");
  input Real receiverClockBias(unit="s");
  output L1Observation observation;
  output Real navigation[5] "Known satellite orbit, corrected pseudorange, and weight";
  output Integer casts;
equation
  when sample(0,samplePeriod) then
    (observation,casts) = receiveL1(sky,antennaEnu,surfaces,elevationMask,
      receiverClockBias,receiverSensitivity);
    navigation = navigationObservation(antennaEnu+sky.range*sky.lineOfSightEnu,sky,observation);
  end when;
end GpsL1Satellite;
