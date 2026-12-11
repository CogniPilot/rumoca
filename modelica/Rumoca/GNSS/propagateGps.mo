within Rumoca.GNSS;
function propagateGps "GPS LNAV orbit and L1 clock correction, IS-GPS-200N Tables 20-III and 20-IV"
  input GpsEphemeris nav;
  input Integer week "Unwrapped GPS week";
  input Real tow(unit="s") "GPS seconds of week, may extend into adjacent weeks";
  output Real ecef[3](each unit="m");
  output Real l1ClockCorrection(unit="s");
protected
  constant Real mu(unit="m3/s2") = 3.986005e14;
  constant Real relativisticFactor = -4.442807633e-10;
  Real a(unit="m");
  Real tk(unit="s");
  Real tc(unit="s");
  Real meanAnomaly(unit="rad");
  Real eccentricAnomaly(unit="rad");
  Real argumentOfLatitude(unit="rad");
  Real u(unit="rad");
  Real radius(unit="m");
  Real inclination(unit="rad");
  Real node(unit="rad");
  Real xOrbital(unit="m");
  Real yOrbital(unit="m");
algorithm
  assert(nav.sqrtA > 0 and nav.e >= 0 and nav.e < 0.5, "GPS ephemeris is outside the LNAV orbit field ranges");
  a := nav.sqrtA^2;
  tk := (week-nav.week)*gpsWeekSeconds+tow-nav.toe;
  meanAnomaly := nav.meanAnomaly0+(sqrt(mu/a^3)+nav.meanMotionCorrection)*tk;
  eccentricAnomaly := meanAnomaly;
  for i in 1:8 loop
    eccentricAnomaly := eccentricAnomaly-
      (eccentricAnomaly-nav.e*sin(eccentricAnomaly)-meanAnomaly)/(1-nav.e*cos(eccentricAnomaly));
  end for;
  argumentOfLatitude := Modelica.Math.atan2(sqrt(1-nav.e^2)*sin(eccentricAnomaly),
    cos(eccentricAnomaly)-nav.e)+nav.argumentOfPerigee;
  u := argumentOfLatitude+nav.latitudeCos*cos(2*argumentOfLatitude)+nav.latitudeSin*sin(2*argumentOfLatitude);
  radius := a*(1-nav.e*cos(eccentricAnomaly))+
    nav.radiusCos*cos(2*argumentOfLatitude)+nav.radiusSin*sin(2*argumentOfLatitude);
  inclination := nav.inclination0+nav.inclinationRate*tk+
    nav.inclinationCos*cos(2*argumentOfLatitude)+nav.inclinationSin*sin(2*argumentOfLatitude);
  node := nav.ascendingNode0+(nav.ascendingNodeRate-gpsEarthRotationRate)*tk-gpsEarthRotationRate*nav.toe;
  xOrbital := radius*cos(u);
  yOrbital := radius*sin(u);
  ecef := {xOrbital*cos(node)-yOrbital*cos(inclination)*sin(node),
           xOrbital*sin(node)+yOrbital*cos(inclination)*cos(node),
           yOrbital*sin(inclination)};
  tc := (week-nav.week)*gpsWeekSeconds+tow-nav.toc;
  l1ClockCorrection := nav.af0+nav.af1*tc+nav.af2*tc^2+
    relativisticFactor*nav.e*nav.sqrtA*sin(eccentricAnomaly)-nav.groupDelay;
end propagateGps;
