within Rumoca.GNSS;
function gpsLook "Sky angles with signal flight time and Earth rotation"
  input GpsEphemeris nav;
  input Integer week;
  input Real tow(unit="s") "Reception GPS seconds of week";
  input Real antennaEcef[3](each unit="m");
  input Real enuRotation[3,3];
  output GpsSky sky;
protected
  Real satellite[3](each unit="m");
  Real delta[3](each unit="m");
  Real localDelta[3](each unit="m");
  Real clockBias(unit="s");
  Real flightTime(unit="s") "Geometric signal transit time";
  Real rotation(unit="rad");
  Real distance(unit="m");
  Real azimuth(unit="rad");
algorithm
  flightTime := 0;
  for i in 1:3 loop
    (satellite,clockBias) := propagateGps(nav,week,tow-flightTime);
    rotation := gpsEarthRotationRate*flightTime;
    delta := {cos(rotation)*satellite[1]+sin(rotation)*satellite[2],
             -sin(rotation)*satellite[1]+cos(rotation)*satellite[2],satellite[3]}-antennaEcef;
    flightTime := sqrt(delta*delta)/lightSpeed;
  end for;
  distance := sqrt(delta*delta);
  localDelta := enuRotation*delta;
  azimuth := Modelica.Math.atan2(localDelta[1],localDelta[2]);
  sky := GpsSky(nav.prn,
    abs((week-nav.week)*gpsWeekSeconds+tow-flightTime-nav.toe) <= nav.fitHalfSpan,
    nav.healthy,if azimuth < 0 then azimuth+2*Modelica.Constants.pi else azimuth,
    Modelica.Math.atan2(localDelta[3],sqrt(localDelta[1]^2+localDelta[2]^2)),
    localDelta/distance,distance,clockBias);
end gpsLook;
