within Rumoca.GNSS;
partial block UrbanGpsReceiver "Receiver frame, clock and world surfaces shared by GPS channels"
  parameter Rumoca.Geodesy.GeodeticOrigin origin;
  parameter Integer week(min=0);
  parameter Real startTow(unit="s",min=0,max=gpsWeekSeconds);
  parameter Integer nSurfaces(min=0) = 0;
  parameter Real surfaces[nSurfaces,15] "World facade rows issued by packSurface";
  parameter Real samplePeriod(unit="s",min=Modelica.Constants.small) = 0.1;
  parameter Real elevationMask(unit="rad") = 0;
  parameter Real receiverSensitivity(min=0) = 1e-6;
  input Real antennaEnu[3](each unit="m");
  input Real receiverClockBias(unit="s") = 0;
protected
  final parameter Real originEcef[3](each unit="m") = Rumoca.Geodesy.wgs84Ecef(origin);
  final parameter Real enuRotation[3,3] = Rumoca.Geodesy.ecefToEnuRotation(origin);
  Real antennaEcef[3](each unit="m");
equation
  antennaEcef = originEcef+transpose(enuRotation)*antennaEnu;
end UrbanGpsReceiver;
