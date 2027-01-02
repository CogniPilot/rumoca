within RumPakStd.Astronomy;
record De440s "JPL DE440 short planetary and lunar ephemeris"
  final parameter String resourceUri = "modelica://RumPakStd/Resources/Astronomy/de440s.bsp";
  final parameter String sha256 = "c1c7feeab882263fc493a9d5a5b2ddd71b54826cdf65d8d17a76126b260a49f2";
  final parameter String referenceFrame = "J2000";
  final parameter Real firstTdb_s = -4734072000 "Seconds from J2000 TDB";
  final parameter Real lastTdb_s = 4735368000 "Seconds from J2000 TDB";
  final parameter Integer targets[14] = {1,2,3,4,5,6,7,8,9,10,301,399,199,299};
  final parameter Integer centres[14] = {0,0,0,0,0,0,0,0,0,0,3,3,1,2};
  annotation(Documentation(info="<html>
<p>Read the coverage bounds as TDB seconds from J2000. Match each target identifier with the
centre at the same index. The record identifies the ephemeris file.
<a href=\"modelica://Rumoca.IO.SPK\">SPK</a> provides readers for its binary format.</p>
</html>"));
end De440s;
