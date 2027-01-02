within RumPakStd.Astronomy;
record Hipparcos "Hipparcos main catalogue through Johnson V magnitude 7.50"
  final parameter String resourceUri = "modelica://RumPakStd/Resources/Astronomy/hipparcos.bin";
  final parameter String sha256 = "25b386588ae26afb470a45ad98298f350f5fd6127f6886450e31793337d6eb78";
  final parameter String referenceFrame = "ICRS";
  final parameter Real epochJulianYear = 1991.25;
  final parameter Integer sources = 25723;
  final parameter Integer fields = 7 "Little-endian binary32 HIP, RA, Dec, V, B-V, muAlphaStar, muDelta";
  annotation(Documentation(info="<html>
<p>The catalogue epoch is Julian year 1991.25. Each source uses seven little-endian binary32
fields, giving 28 bytes per entry. The record specifies 25723 sources through Johnson V
magnitude 7.50.</p>
</html>"));
end Hipparcos;
