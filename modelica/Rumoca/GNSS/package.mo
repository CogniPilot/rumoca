within Rumoca;
package GNSS "Satellite geometry and receiver observations for a local world"
  constant Real lightSpeed(unit="m/s") = 299792458;
  constant Real gpsL1(unit="Hz") = 1575.42e6;
  constant Real l1Wavelength(unit="m") = lightSpeed/gpsL1;
  constant Real gpsWeekSeconds(unit="s") = 604800;
  constant Real gpsEarthRotationRate(unit="rad/s") = 7.2921151467e-5 "GPS broadcast frame rotation";
  annotation(Documentation(info="<html>
<p>The package represents satellite and receiver data for a simulated local world. Time within
a GPS week uses seconds and the week lasts 604800 s. Frequency is in hertz. The L1 wavelength
in metres is <code>lightSpeed/gpsL1</code>, about 0.1903 m.</p>
</html>"));
end GNSS;
