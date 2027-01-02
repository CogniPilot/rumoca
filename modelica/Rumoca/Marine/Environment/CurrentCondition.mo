within Rumoca.Marine.Environment;
model CurrentCondition "Runtime velocity boundary condition in east, north and up"
  input Real speed(min=0, unit="m/s");
  input Real bearing(unit="deg") "True heading toward which the water moves";
  output Real incident[3](each unit="m/s");
protected
  constant Real radiansPerDegree=0.017453292519943295;
  Real heading;
equation
  heading = radiansPerDegree*bearing;
  incident = {speed*sin(heading), speed*cos(heading), 0};
  annotation(Documentation(info="<html>
<p>Supply the direction the water travels, in degrees clockwise from true north. At zero
degrees all speed goes into the north component. At 90 degrees it goes east. The
vertical component is always zero.</p>
<p>If starting with an angle in radians from east toward north, as in
<a href=\"modelica://Rumoca.Weather.Sample\">Sample</a>, convert it to degrees and
subtract it from 90.</p>
</html>"));
end CurrentCondition;
